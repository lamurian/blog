---
title: Most Are Still Alive
description: >-
  A doctor asks how long people live, and most of those we followed have not
  died yet. Kaplan-Meier curves and hazard ratios make use of the living, and
  cumulative incidence copes with more than one way to die.
date: 2021-03-06T00:00:00.000Z
weight: 190
tags:
  - survival-analysis
  - epidemiology
  - r
math: true
params:
  kind: lecture
---


"We can forecast months," says the doctor, who has been looking at your dengue
chart. "Patients do not ask about months. So: how long do people live?"

Our 303 heart patients cannot say: their folder holds one day of each. The
statistician brings down records of 9,218 adults in the United
States, aged 40 to 79, examined in a national health survey from 2005 to 2010.
Public death records say who had died by the end of 2019, with a few details
altered to protect people. We count these people without the survey's weights,
so what follows speaks for them, not for all US adults or the doctor's
patients.

They were watched for up to 15 years. At the end,
81 in every 100 were still alive.

This is a short introduction to **survival analysis**, the handling of times
until something happens. [Eleven Years Later](/lectures/community-epidemiology/cohort/)
draws curves for these same people; here we ask why the curves work.

{{% lectures/code %}}

``` r
library(survival)
library(ggplot2)
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
cohort$high <- with(cohort, sbp >= 140 | dbp >= 90 | treated == 1)
cohort$years <- cohort$months / 12 # time watched
c(people = nrow(cohort), died = sum(cohort$died))
```

    people   died 
      9218   1712 

{{% /lectures/code %}}

## The average of the dead

The doctor's first idea: add up how long they lived, and divide, starting each
clock at the examination. For the 1,712 who died we know the
time exactly. It averages 6.7
years. "Under seven years? Half of these people were under
58."

A second idea throws nobody away: treat the living as if they had died on the
last day we saw them. To test both ideas, we pretend that the records had
stopped earlier.

{{% lectures/table id="tbl-wrong" %}}

<div class="table-scroll">

| If records stop    | Average of the dead | Living counted as dead |
|:-------------------|--------------------:|-----------------------:|
| after 5 years      |                 2.6 |                    4.9 |
| after 10 years     |                 5.5 |                    9.3 |
| at the end of 2019 |                 6.7 |                   10.8 |

</div>

<!--slot-->
Table 1: Two "average lifetimes", in years. Both grow when we watch for longer.
{{% /lectures/table %}}

<a href="#tbl-wrong" class="quarto-xref">Table 1</a> gives both away. These averages measure how long we looked.

So ask something smaller: how many die within ten years? Some living people had
been watched for less than ten, because the records stopped. Leave them out.

That gives 18 deaths in 100, and it is too high: the
method below gets 15. We removed 1,445 people, every one of them alive, and kept those
examined in the same years who had died.

Now take eight people of 70 or older, picked by hand to show the endings.

<figure id="fig-lines">
<img src="figures/fig-lines-1.svg" alt="Eight horizontal lines starting at year zero, one for each person, A to H. A, B, C, E and G end in a cross, meaning a death, between 2 and 12 years. D, F and H end in an open circle, alive, at about 9, 11 and 14 years." loading="lazy">
<figcaption>Figure 1: Eight people from the records. A cross says how long. A circle says only “at least this long”.</figcaption>
</figure>

The circles in <a href="#fig-lines" class="quarto-xref">Figure 1</a> are the trouble. Such a time is called **censored**:
the person lived at least so long, and we know nothing after that. It is half an
answer.

{{% lectures/code %}}

``` r
stopped <- function(at) {
  seen <- pmin(cohort$years, at)          # time watched
  died <- cohort$died == 1 & cohort$years <= at
  c(dead_only = mean(seen[died]), all_as_dead = mean(seen))
}
wrong <- sapply(c(5, 10, 15), stopped)
colnames(wrong) <- c("5 years", "10 years", "all")
round(wrong, 1)
```

                5 years 10 years  all
    dead_only       2.6      5.5  6.7
    all_as_dead     4.9      9.3 10.8

``` r
short <- cohort$died == 0 & cohort$months < 120
sum(short) # alive, watched less than 10 years
```

    [1] 1445

``` r
dead10 <- cohort$died == 1 & cohort$months <= 120
km10 <- 1 - summary(survfit(Surv(years, died) ~ 1, cohort),
                    times = 10)$surv
c(left_out = mean(dead10[!short]), kaplan_meier = km10)
```

        left_out kaplan_meier 
       0.1768944    0.1508215 

``` r
ids <- c(3271, 574, 2998, 6148, 904, 2925, 1007, 217)
few <- cohort[match(ids, cohort$person), ]
few$who <- LETTERS[1:8]
few$cause <- ifelse(few$heart_death == 1, "heart", "other")
few$cause[few$died == 0] <- "alive"
print(few[, c("who", "age", "years", "cause")],
      digits = 3, row.names = FALSE)
```

     who age years cause
       A  74  2.08 heart
       B  78  4.50 other
       C  78  7.00 other
       D  70  9.25 alive
       E  79 10.00 heart
       F  71 11.00 alive
       G  79 12.00 other
       H  77 14.00 alive

``` r
ends <- c("Died", "Alive when last seen")
few$end <- factor(ends[2 - few$died], levels = ends)
few$name <- factor(paste("Person", few$who),
                   levels = paste("Person", rev(few$who)))
ggplot(few, aes(years, name)) +
  geom_segment(aes(x = 0, xend = years, yend = name),
               colour = "grey60", linewidth = 1.2) +
  geom_point(aes(shape = end, colour = end), size = 4,
             stroke = 1.6) +
  scale_shape_manual(values = c(4, 1)) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_x_continuous(limits = c(0, 15), breaks = seq(0, 15, 3)) +
  labs(x = "Years since the examination", y = NULL,
       shape = NULL, colour = NULL)
```

{{% /lectures/code %}}

## Count only those still watched

Living to year ten means getting past every earlier moment at which somebody
died. At each such moment we know who was still in view, and how many of them
got past it.

{{% lectures/walkthrough id="1" %}}
What share of the eight is still alive at year 14?
<!--slot-->

1.  At year 2.1 all eight are watched, and A dies.

    share past: 7/8

2.  B dies at year 4.5 and C at year 7,
    with seven and then six watched.

    6/7 and then 5/6

3.  At year 9.2 the records on D end, with D alive. Nothing
    changes, but D is no longer counted.

4.  At year 10 E dies. Four were still watched.

    share past: 3/4

5.  F drops out of view alive. At year 12 G dies, with two
    watched.

    share past: 1/2

6.  Multiply the shares.

    7/8 × 6/7 × 5/6 × 3/4 × 1/2 =
    0.23

{{% lectures/result %}}

We estimate that 23 in 100 are still alive at year 14.
Counting D, F and H as alive for good would give 38.
Leaving them out would give 0.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$S(t) = \prod_{t_i \le t} \left(1 - \frac{d_i}{n_i}\right)$$

\(S(t)\) is the share alive at time <span class="lc-nowrap">\(t\).</span> At each time \(t_i\) with a death,
\(d_i\) die of the \(n_i\) still watched. \(\prod\) means "multiply them all".

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
few$watched <- 8:1 # still in view just before each ending
few$past <- 1 - few$died / few$watched
few$alive <- cumprod(few$past)
print(few[, c("who", "years", "died", "watched", "alive")],
      digits = 2, row.names = FALSE)
```

     who years died watched alive
       A   2.1    1       8  0.88
       B   4.5    1       7  0.75
       C   7.0    1       6  0.63
       D   9.2    0       5  0.63
       E  10.0    1       4  0.47
       F  11.0    0       3  0.47
       G  12.0    1       2  0.23
       H  14.0    0       1  0.23

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This draws the **Kaplan-Meier** curve.[^1] Each person counts for as long as
we could see them. It takes for granted that those who drop out of view go on to
live like those who stay. Here the watching stopped because the records did. A
patient who stops coming because of feeling worse would break it.

A computer does the same for everybody. We split them by **high blood
pressure**: 140/90 mm Hg or higher, or under treatment.

<figure id="fig-km">
<img src="figures/fig-km-1.svg" alt="Two survival curves over 14 years, starting at 100 percent. The curve without high pressure stays higher, at 91 percent at 10 years. The curve with high pressure is at 79 percent at 10 years. The gap widens steadily, and neither falls below half." loading="lazy">
<figcaption>Figure 2: Share still alive, with 95% confidence bands and the numbers still watched. These people, not adjusted for age.</figcaption>
</figure>

Neither curve in <a href="#fig-km" class="quarto-xref">Figure 2</a> falls to one half. So there is no **median survival**,
the time by which half have died. We can read any earlier moment. Ten years on,
91 in 100 without high pressure were alive, and
79 with it.

If blood pressure had nothing to do with when people died, a gap this large
would turn up by chance in fewer than 1 study in 1,000 (the **log-rank
test**).

{{% lectures/deeper %}}
Survival, hazard, and how sure the curve is
<!--slot-->

Let \(T\) be the time of death. Three functions say the same thing in three
ways: survival, hazard and cumulative hazard.

$$S(t) = P(T > t)$$

$$h(t) = \lim_{\Delta \to 0}
  \frac{P(T < t + \Delta \mid T \ge t)}{\Delta}$$

$$H(t) = \int_0^t h(u)\, du$$

The hazard is the density \(f\) over the survival, <span class="lc-nowrap">\(h = f/S\).</span> Since
<span class="lc-nowrap">\(f = -S'\),</span> it follows that <span class="lc-nowrap">\(h = -(\ln S)'\),</span> and so <span class="lc-nowrap">\(S(t) = e^{-H(t)}\).</span> See
also [The Shape of Chance](/lectures/statistics/distributions/).

**Why the product.** Give each death time \(t_i\) its own chance \(q_i\) of
dying then, for those who reach it. The likelihood is a row of binomial terms,
<span class="lc-nowrap">\(q_i^{d_i} (1 - q_i)^{n_i - d_i}\),</span> and each is highest at
<span class="lc-nowrap">\(q_i = d_i / n_i\).</span> So Kaplan-Meier is a maximum likelihood estimate that
assumes no shape for the curve.

**How sure.** The delta method of
[Which World Fits?](/lectures/statistics/likelihood/), applied to <span class="lc-nowrap">\(\ln S\),</span>
gives Greenwood's formula:

$$\operatorname{Var} \hat S(t) \approx \hat S(t)^2
  \sum_{t_i \le t} \frac{d_i}{n_i (n_i - d_i)}$$

A close relative sums the steps of the hazard, \(\hat H = \sum d_i/n_i\) (the
**Nelson-Aalen** estimate). Here \(e^{-\hat H}\) is
0.8493 against 0.8492 for the product.

**Restricted mean.** A plain mean needs the whole curve. The area under it up to
a chosen time does not, and is the average number of years alive within that
time.

Of the first 13 years after the examination, these people were alive for
11.8 years on average.

**When leaving is informative.** We now spoil the records ourselves, in two
invented ways. First, half of everybody gets a second date, picked by lot
within 15 years, at which they drop out of view if they are still there. Second,
half of those who were going to die drop out of view six months before.

Losing people by lot gives a ten-year survival of
84.9%, against
84.9% from the full records. Losing them
because death is near gives 92.3%. The
records alone cannot say which kind of loss they hold.

{{% lectures/code %}}

``` r
upto <- all_km$time <= 10
d <- all_km$n.event[upto]
n <- all_km$n.risk[upto]
S <- prod(1 - d / n)
se <- S * sqrt(sum(d / (n * (n - d))))
theirs <- summary(all_km, times = 10)
rbind(by_hand = c(S, se),
      survfit = c(theirs$surv, theirs$std.err))
```

                 [,1]        [,2]
    by_hand 0.8491785 0.003754534
    survfit 0.8491785 0.003754534

``` r
before <- all_km$time < 13
width <- diff(c(0, all_km$time[before], 13))
area <- sum(width * c(1, all_km$surv[before]))
c(by_hand = area,
  survfit = summary(all_km, rmean = 13)$table[["rmean"]])
```

     by_hand  survfit 
    11.79457 11.79457 

``` r
ten_year <- function(t, died) {
  summary(survfit(Surv(t, died) ~ 1), times = 10)$surv
}
set.seed(4) # everything below is invented
half <- runif(nrow(cohort)) < 0.5
leave <- ifelse(half, runif(nrow(cohort), 0, 15), Inf)
by_lot <- pmin(cohort$years, leave)
seen_die <- cohort$died == 1 & cohort$years <= leave
sick <- cohort$died == 1 & half
before_death <- ifelse(sick, pmax(cohort$years - 0.5, 0.01),
                       cohort$years)
spoiled <- c(
  as_recorded = ten_year(cohort$years, cohort$died),
  lost_by_lot = ten_year(by_lot, seen_die),
  lost_when_ill = ten_year(before_death,
                           cohort$died == 1 & !sick))
round(100 * spoiled, 1)
```

      as_recorded   lost_by_lot lost_when_ill 
             84.9          84.9          92.3 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

"Fine," says the doctor. "And the one who has already got through eight years?"

{{% lectures/code %}}

``` r
km <- survfit(Surv(years, died) ~ high, data = cohort)
ten <- summary(km, times = 10)
round(cbind(alive = ten$surv, low = ten$lower, up = ten$upper), 3)
```

         alive   low    up
    [1,] 0.907 0.898 0.915
    [2,] 0.788 0.776 0.801

``` r
logrank <- survdiff(Surv(years, died) ~ high, data = cohort)
logrank
```

    Call:
    survdiff(formula = Surv(years, died) ~ high, data = cohort)

                  N Observed Expected (O-E)^2/E (O-E)^2/V
    high=FALSE 4734      550      919       148       321
    high=TRUE  4484     1162      793       172       321

     Chisq= 321  on 1 degrees of freedom, p= <2e-16 

``` r
all_km <- survfit(Surv(years, died) ~ 1, data = cohort)
old_km <- survfit(Surv(years, died) ~ 1,
                  data = cohort[cohort$age >= 70, ])
c(all = summary(all_km, times = 10)$surv,
  age70 = summary(old_km, times = 10)$surv)
```

          all     age70 
    0.8491785 0.6336267 

``` r
grid <- summary(km, times = seq(0, 14, 1 / 12))
alive <- data.frame(years = grid$time, share = 100 * grid$surv,
  low = 100 * grid$lower, up = 100 * grid$upper,
  group = ifelse(grid$strata == "high=TRUE", "High", "Not high"))
ticks <- c(0, 5, 10, 13)
risk <- summary(km, times = ticks)
under <- data.frame(years = risk$time,
  y = ifelse(risk$strata == "high=TRUE", -24, -12),
  n = num(risk$n.risk),
  group = ifelse(risk$strata == "high=TRUE", "High", "Not high"))
dots <- data.frame(years = 10, share = 100 * ten$surv,
  group = c("Not high", "High"), at = c(10, -10))
ggplot(alive, aes(years, share, colour = group)) +
  geom_ribbon(aes(ymin = low, ymax = up, fill = group),
              alpha = 0.2, colour = NA) +
  geom_line(aes(linetype = group), linewidth = 0.9) +
  geom_point(data = dots, size = 2.5) +
  geom_text(data = dots, show.legend = FALSE,
            aes(y = share + at, label = round(share))) +
  geom_text(data = under, aes(years, y, label = n),
            show.legend = FALSE) +
  annotate("text", x = 5, y = 106, label = "not high pressure",
           colour = "#0f7981") +
  annotate("text", x = 5, y = 68, label = "high pressure",
           colour = "#8a4b00") +
  annotate("text", x = 0, y = 4, hjust = 0,
           label = "Still watched:") +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_fill_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  scale_x_continuous(breaks = ticks, limits = c(-0.5, 14)) +
  scale_y_continuous(breaks = seq(0, 100, 25),
                     limits = c(-28, 112)) +
  labs(x = "Years since the examination", y = "Still alive (%)") +
  theme(legend.position = "none")
```

{{% lectures/then %}}
Survival, hazard, and how sure the curve is
{{% /lectures/then %}}
{{% /lectures/code %}}

## The danger at this moment

For that person, what counts is how fast death comes among those still there.
So take each year of follow-up on its own, and divide its deaths by the years
that people were watched in it.

<figure id="fig-hazard">
<img src="figures/fig-hazard-1.svg" alt="Two jagged lines over 13 years on a logarithmic scale. The line with high blood pressure lies above the other in every year, from about 1.7 to about 4.2 deaths per 100 per year. The line without goes from about 0.6 to about 1.9. The distance between them wanders but shows no steady change." loading="lazy">
<figcaption>Figure 3: Deaths per 100 years watched, to year 13. On this scale an equal gap is an equal ratio.</figcaption>
</figure>

What <a href="#fig-hazard" class="quarto-xref">Figure 3</a> shows is the **hazard**: the danger at this moment, for those
who are still there. It climbs in both groups, as the people grow older.

Divide one group's hazard by the other's and you have a **hazard ratio**. Year by
year it jumps between 1.9 and
3.5. The **Cox model** compares the groups at every
moment when somebody dies, among those still watched, and finds the one ratio
that fits all those moments best.[^2]

It is 2.45, with plausible values from
2.22 to 2.72 (a 95% confidence
interval). People with high pressure are older, though. For people of the same
age and sex it is 1.40 (1.26 to
1.56).

This does not mean that 2.45 times as many die: wait long
enough and everybody has, in both groups. Nor that they die
2.45 times sooner: it holds no years. And neither ratio
shows what lowering the pressure would do. We watched, and changed nothing.

A single ratio also makes a promise, **proportional hazards**: the two hazards
may rise and fall, but their ratio stays put. In <a href="#fig-hazard" class="quarto-xref">Figure 3</a> the gap wanders
without drifting one way, so here the promise holds well enough. Across ages it
does worse: the ratio is larger in the young than in the old.

{{% lectures/deeper %}}
What the Cox model maximises, the check, and another clock
<!--slot-->

The model is <span class="lc-nowrap">\(h(t \mid x) = h_0(t)\, e^{\beta x}\),</span> with the baseline hazard
\(h_0\) left free. At a death, ask: given that somebody among those watched died
just now, what was the chance that it was this person? The baseline cancels:

$$\frac{h_0(t)\, e^{\beta x_i}}{\sum_j h_0(t)\, e^{\beta x_j}}
  = \frac{e^{\beta x_i}}{\sum_j e^{\beta x_j}}$$

The sum runs over everybody still watched. The product of these chances over all
deaths is the **partial likelihood**. Deaths recorded in the same month share
one sum (Breslow's way; R's default, Efron's, differs slightly).

**The check.** At each death, compare the person who died with the average of
those watched just then, each weighted by <span class="lc-nowrap">\(e^{\beta x}\).</span> These differences
are **Schoenfeld residuals**. If they drift with time, the ratio is changing.

For high blood pressure, a trend at least this strong would turn up in about
60 studies in 100 if the ratio held steady
(p = 0.60). No drift was found, which is not
proof that there is none. For age in the adjusted model it would be about
2 studies in 1,000
(p = 0.002), a sign that age's own ratio changes.
[Eleven Years Later](/lectures/community-epidemiology/cohort/) follows that up, and the
ratios by age.

**Another clock.** We counted from the examination. We can count from birth
instead. Each person then enters the curve at their age at the examination, and
is not counted as at risk before it (**delayed entry**).

For somebody alive at 40, the age by which half have died comes out near
83 (95% confidence interval 82 to
84). It rests on much: that those who joined at 70 show what
those who joined at 40 will meet at 70, though born decades apart, and that the
death rates of 2005 to 2019 stay. The survey also leaves out people in nursing
homes and other institutions.

{{% lectures/code %}}

``` r
months <- sort(unique(cohort$months[cohort$died == 1]))
sets <- as.data.frame(t(sapply(months, function(m) {
  here <- cohort$months >= m
  now <- cohort$months == m & cohort$died == 1
  c(n1 = sum(here & cohort$high),
    n0 = sum(here & !cohort$high),
    d = sum(now), d1 = sum(now & cohort$high))
})))
partial <- function(b) {
  with(sets, sum(d1 * b - d * log(n1 * exp(b) + n0)))
}
best <- optimize(partial, c(-3, 3), maximum = TRUE)$maximum
theirs <- coxph(Surv(months, died) ~ high, data = cohort,
                ties = "breslow")
c(by_hand = exp(best), coxph = exp(coef(theirs))[[1]])
```

     by_hand    coxph 
    2.452382 2.452426 

``` r
cox.zph(crude)
```

           chisq df   p
    high    0.27  1 0.6
    GLOBAL  0.27  1 0.6

``` r
check <- cox.zph(adj)
check
```

            chisq df      p
    high    0.175  1 0.6756
    age     9.612  1 0.0019
    sex     3.543  1 0.0598
    GLOBAL 15.268  3 0.0016

``` r
age_km <- survfit(Surv(age, age + years, died) ~ 1,
                  data = cohort)
middle <- quantile(age_km, 0.5)
unlist(middle)
```

    quantile.50    lower.50    upper.50 
       83.08333    82.41667    83.66667 

``` r
by_group <- survfit(Surv(age, age + years, died) ~ high,
                    data = cohort)
quantile(by_group, 0.5)$quantile
```

                     50
    high=FALSE 84.66667
    high=TRUE  81.08333

{{% /lectures/code %}}
{{% /lectures/deeper %}}

So far every death is the same death. The doctor has a narrower question.

{{% lectures/code %}}

``` r
year_rate <- function(k, group) {
  part <- cohort[cohort$high == group, ]
  watched <- sum(pmax(0, pmin(part$years, k) - (k - 1)))
  died <- sum(part$died == 1 & part$years > k - 1 &
                part$years <= k)
  100 * died / watched
}
yearly <- data.frame(year = 1:13,
  high = sapply(1:13, year_rate, group = TRUE),
  not_high = sapply(1:13, year_rate, group = FALSE))
yearly$ratio <- yearly$high / yearly$not_high
round(yearly, 2)
```

       year high not_high ratio
    1     1 1.68     0.61  2.74
    2     2 1.60     0.77  2.08
    3     3 1.95     0.86  2.27
    4     4 1.90     0.65  2.92
    5     5 2.03     0.74  2.74
    6     6 2.42     1.12  2.16
    7     7 3.31     0.96  3.46
    8     8 3.04     1.17  2.60
    9     9 2.95     1.37  2.16
    10   10 2.88     1.54  1.87
    11   11 3.49     1.33  2.61
    12   12 3.22     1.36  2.37
    13   13 4.20     1.91  2.20

``` r
long <- data.frame(year = rep(yearly$year, 2),
  rate = c(yearly$high, yearly$not_high),
  group = rep(c("High pressure", "Not high"), each = 13))
ggplot(long, aes(year, rate, colour = group, shape = group)) +
  geom_line(aes(linetype = group), linewidth = 0.8) +
  geom_point(size = 2.5) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  scale_x_continuous(breaks = c(1, 4, 7, 10, 13)) +
  scale_y_log10(breaks = c(0.5, 1, 2, 4), limits = c(0.5, 5)) +
  labs(x = "Year of follow-up", y = "Deaths per 100 per year",
       colour = NULL, shape = NULL, linetype = NULL)
```

``` r
crude <- coxph(Surv(years, died) ~ high, data = cohort)
adj <- coxph(Surv(years, died) ~ high + age + sex, data = cohort)
hr <- function(m) c(ratio = exp(coef(m))[[1]],
                    exp(confint(m))[1, ])
round(rbind(crude = hr(crude), same_age_sex = hr(adj)), 2)
```

                 ratio 2.5 % 97.5 %
    crude         2.45  2.22   2.72
    same_age_sex  1.40  1.26   1.56

{{% lectures/then %}}
What the Cox model maximises, the check, and another clock
{{% /lectures/then %}}
{{% /lectures/code %}}

## Two ways to die

"My patients are old," says the doctor, "and it is the heart they ask about. How
many will die of it?"

Of these people, 1,728 were 70 or older at the start.
By the end 183 of them had died
of heart disease, as the death certificate names it, and
594 of
something else, strokes included. Somebody who has died of cancer can no longer
die of heart disease. These are **competing risks**.

The tempting way: draw Kaplan-Meier for heart deaths, and treat every other
death like D above, as lost from view. One minus the curve then says
15.4 in 100 by year 13. In fact
12.0 in 100 had died of the heart by then.

Why the gap? "Lost from view" means still out there, living like the rest.
Somebody who died of cancer is not. The method shares their future among the
living, heart deaths and all. It answers for a world in which nobody dies of
anything else.

{{% lectures/walkthrough id="2" %}}
How many of the eight died of the heart?
<!--slot-->

A and E died of heart disease; B, C and G of something else. At each death,
take the share alive just before, from the first walkthrough, times the share of
those watched who die of this cause.

1.  A, at year 2.1: everybody was alive just before.

    1 × 1/8 = 8/64

2.  E, at year 10: five in eight were alive just before, and
    four were watched.

    5/8 × 1/4 = 10/64

3.  Add the two for the heart. The same for B, C and G gives the rest.

    heart: 18/64

    other: 31/64

4.  With the 15/64 still alive, everybody is there once.

    18/64 + 31/64 + 15/64 = 1

{{% lectures/result %}}

28 in 100 died of the heart and
48 of something else. One minus Kaplan-Meier would say
34 and 64, together
99 in 100, when only 77 had
died.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
before <- c(1, head(few$alive, -1))
step <- before * few$died / few$watched
cif <- tapply(step, few$cause, sum)
round(cif[c("heart", "other")], 3)
```

    heart other 
    0.281 0.484 

``` r
one_minus <- sapply(c("heart", "other"), function(k) {
  1 - prod(1 - (few$cause == k) / few$watched)
})
round(one_minus, 3)
```

    heart other 
    0.344 0.643 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The share who have in fact died of one cause by a given time is its
**cumulative incidence**. <a href="#fig-stack" class="quarto-xref">Figure 4</a> shows it from 70 on.

<figure id="fig-stack">
<img src="figures/fig-stack-1.svg" alt="A stacked area chart over 13 years. The bottom band, died of heart disease, grows from 0 to 12 percent. The middle band, died of something else, grows to 39 percent. The top band, still alive, shrinks from 100 to 49 percent." loading="lazy">
<figcaption>Figure 4: From 70 on: at every time the three shares add up to 100.</figcaption>
</figure>
{{% lectures/keynumber %}}
12 in 100
<!--slot-->

of those who were 70 or older had died of heart disease 13 years on. The method
that forgets the other causes says 15.

{{% /lectures/keynumber %}}

Plausible values for that share run from 10 to
14 in 100 (a 95% confidence interval). The error shows
most plainly when both causes are added up, as in <a href="#fig-sum" class="quarto-xref">Figure 5</a>.

<figure id="fig-sum">
<img src="figures/fig-sum-1.svg" alt="Two horizontal bars. For one minus Kaplan-Meier, heart 15.4 plus other 42.1 makes 57.5. For cumulative incidence, heart 12.0 plus other 39.0 makes 51.0. A dashed line marks all deaths at 51.0, where the second bar ends and the first runs past it." loading="lazy">
<figcaption>Figure 5: Deaths by year 13 per 100 people of 70 or older. The upper bar counts more deaths than there were.</figcaption>
</figure>

Where other deaths are fewer, the two ways nearly agree. In the whole cohort at
ten years the heart took
3.2
in 100, and the tempting way says
3.4.

{{% lectures/takeaway %}}

To say how many will die of one cause, use cumulative incidence. One minus
Kaplan-Meier says too many when something else can get there first.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
cohort$cause <- factor(ifelse(cohort$died == 0, "alive",
  ifelse(cohort$heart_death == 1, "heart", "other")),
  levels = c("alive", "heart", "other"))
old <- cohort[cohort$age >= 70, ]
aj <- survfit(Surv(years, cause) ~ 1, data = old)
at13 <- summary(aj, times = 13)
real <- setNames(at13$pstate[1, ], aj$states)
naive <- sapply(c("heart", "other"), function(k) {
  fit <- survfit(Surv(years, cause == k) ~ 1, data = old)
  1 - summary(fit, times = 13)$surv
})
all13 <- 1 - summary(survfit(Surv(years, died) ~ 1, data = old),
                     times = 13)$surv
round(100 * real, 1)
```

     (s0) heart other 
       49    12    39 

``` r
round(100 * c(naive, sum_of_both = sum(naive), all = all13), 1)
```

          heart       other sum_of_both         all 
           15.4        42.1        57.5        51.0 

{{% lectures/then %}}
How many of the eight died of the heart?
{{% /lectures/then %}}

``` r
monthly <- summary(aj, times = seq(0, 13, 1 / 12))
bands <- c("Alive", "Something else", "Heart")
stack <- data.frame(
  years = rep(monthly$time, 3),
  share = 100 * c(monthly$pstate[, 1], monthly$pstate[, 3],
                  monthly$pstate[, 2]),
  state = factor(rep(bands, each = length(monthly$time)),
                 levels = bands))
words <- data.frame(years = 12.8,
  share = c(75, 31, 4.5),
  label = sprintf("%s: %.0f",
    c("Alive", "Something else", "Heart disease"),
    100 * real[c("(s0)", "other", "heart")]))
ggplot(stack, aes(years, share)) +
  geom_area(aes(fill = state), colour = "white") +
  geom_text(data = words, aes(label = label), hjust = 1,
            colour = c("#161c26", "#161c26", "white")) +
  scale_fill_manual(values = c("#cfe6e7", "#c9c9c9", "#8a4b00")) +
  scale_x_continuous(breaks = c(0, 5, 10, 13), expand = c(0, 0)) +
  scale_y_continuous(breaks = seq(0, 100, 25), expand = c(0, 0)) +
  labs(x = "Years since the examination", y = "Share (%)") +
  theme(legend.position = "none")
```

``` r
ways <- c("One minus\nKaplan-Meier", "Cumulative\nincidence")
bars <- data.frame(
  way = factor(rep(ways, each = 2), levels = rev(ways)),
  cause = factor(rep(c("Heart", "Something else"), 2),
                 levels = c("Something else", "Heart")),
  share = 100 * c(naive, real[c("heart", "other")]))
ggplot(bars, aes(share, way, fill = cause)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = sprintf("%.1f", share)),
            position = position_stack(vjust = 0.5),
            colour = rep(c("white", "#161c26"), 2)) +
  geom_vline(xintercept = 100 * all13, linetype = "dashed") +
  scale_fill_manual(values = c("Heart" = "#8a4b00",
    "Something else" = "#c9c9c9"),
    breaks = c("Heart", "Something else")) +
  scale_x_continuous(expand = c(0, 0), limits = c(0, 60),
                     breaks = c(0, 20, 40, round(100 * all13))) +
  labs(x = "Per 100 people (dashed: all deaths)", y = NULL,
       fill = NULL)
```

{{% /lectures/code %}}

## Which question are you asking?

"So does high pressure matter for the heart or not?" There are two questions in
that.

One is about what drives the disease: among those still alive, does this kind of
death come faster with high pressure? That is a hazard for one cause, and here
censoring the other deaths is right, since it asks only about the living. The
other asks how many will in the end die this way: cumulative incidence.

{{% lectures/table id="tbl-both" %}}

<div class="table-scroll">

| After ten years        | High pressure | Not high | Hazard ratio |
|:-----------------------|--------------:|---------:|-------------:|
| Died of heart disease  |             9 |        7 |         1.46 |
| Died of something else |            28 |       28 |         1.05 |
| Still alive            |            63 |       65 |              |

</div>

<!--slot-->
Table 2: People of 70 or older: shares ten years on, per 100, and hazard ratios for equal age and sex.
{{% /lectures/table %}}

Among the living, heart death came faster with high pressure (hazard ratio
1.46, plausible values
1.02 to 2.07), and
other deaths hardly (1.05,
0.88 to 1.26). The
shares in <a href="#tbl-both" class="quarto-xref">Table 2</a> are not adjusted for age or sex, and the two heart figures
are too uncertain to rank firmly.

The two answers can even point different ways, because the share who die of one
thing also depends on how fast everything else takes people. In patients
admitted to hospital with heart failure, Austin and colleagues found that cancer
hardly changed the rate of heart death among the living, yet fewer of those with
cancer came to die of the heart.[^3] That is no shield for the
heart. Cancer gets there first. So report both, for every cause.[^4]

{{% lectures/deeper %}}
The estimator for competing risks, and Fine and Gray
<!--slot-->

With causes <span class="lc-nowrap">\(k\),</span> write \(d_{ki}\) for the deaths from cause \(k\) at time
\(t_i\) and \(d_i\) for all deaths then. The cumulative incidence is

$$F_k(t) = \sum_{t_i \le t} S(t_{i-1}) \, \frac{d_{ki}}{n_i}$$

where \(S(t_{i-1})\) is the Kaplan-Meier share alive from any cause just before
\(t_i\) (the **Aalen-Johansen** estimate). Every death goes to exactly one
cause, so <span class="lc-nowrap">\(S(t) + \sum_k F_k(t) = 1\).</span> One minus Kaplan-Meier for cause \(k\)
is the same sum with \(S_k\) in place of <span class="lc-nowrap">\(S\),</span> where \(S_k\) counts only deaths
of that cause. Fewer deaths make <span class="lc-nowrap">\(S_k \ge S\),</span> so it can only come out larger.

Could one minus Kaplan-Meier be read as "the risk if nobody died of anything
else"? Only if those who die of other causes would have had the same danger of
heart death as those who lived. No records of this kind can check that.

**Fine and Gray** model the cumulative incidence directly.[^5] Their
**subdistribution hazard** keeps those who died of another cause in the group at
risk. That is odd as a picture of the world, but it ties one ratio to the share
who die of the cause: a ratio above 1 means a higher cumulative incidence. In R,
`finegray()` prepares weighted records for `coxph()`.

Over all ages, for high pressure, the two kinds of ratio are close: the hazard
for one cause gives 1.88 (heart) and
1.30 (other), Fine and Gray
1.84 and 1.28. They need not be.
The model assumes its own ratio is steady over time.

{{% lectures/code %}}

``` r
m <- sort(unique(old$months[old$died == 1]))
n <- sapply(m, function(x) sum(old$months >= x))
dh <- sapply(m, function(x) {
  sum(old$months == x & old$cause == "heart")
})
d <- sapply(m, function(x) sum(old$months == x & old$died == 1))
alive_before <- c(1, head(cumprod(1 - d / n), -1))
by_hand <- sum((alive_before * dh / n)[m <= 13 * 12])
c(by_hand = by_hand, survfit = real[["heart"]])
```

      by_hand   survfit 
    0.1201271 0.1201271 

``` r
fine <- sapply(c("heart", "other"), function(k) {
  rows <- finegray(Surv(years, cause) ~ high + age + sex,
                   data = cohort, etype = k)
  fit <- coxph(Surv(fgstart, fgstop, fgstatus) ~ high + age + sex,
               weights = fgwt, data = rows)
  exp(coef(fit))[[1]]
})
specific <- sapply(c("heart", "other"), function(k) {
  fit <- coxph(Surv(years, cause == k) ~ high + age + sex,
               data = cohort)
  exp(coef(fit))[[1]]
})
round(rbind(cause_specific = specific, fine_gray = fine), 2)
```

                   heart other
    cause_specific  1.88  1.30
    fine_gray       1.84  1.28

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
ratio <- sapply(c("heart", "other"), function(k) {
  fit <- coxph(Surv(years, cause == k) ~ high + age + sex,
               data = old)
  c(exp(coef(fit))[[1]], exp(confint(fit))[1, ])
})
rownames(ratio) <- c("ratio", "low", "up")
round(ratio, 2)
```

          heart other
    ratio  1.46  1.05
    low    1.02  0.88
    up     2.07  1.26

``` r
by_high <- survfit(Surv(years, cause) ~ high, data = old)
g10 <- summary(by_high, times = 10)
shares <- 100 * g10$pstate # rows: not high, high
colnames(shares) <- by_high$states
round(shares, 1)
```

         (s0) heart other
    [1,] 64.7   7.1  28.2
    [2,] 62.9   9.2  27.9

``` r
round(100 * cbind(g10$lower[, 2], g10$upper[, 2]), 1)
```

         [,1] [,2]
    [1,]  5.1  9.8
    [2,]  7.7 11.0

{{% lectures/then %}}
The estimator for competing risks, and Fine and Gray
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we tell the doctor

> Most are still alive, so there is no average lifetime to give. Ten years after
> their examination 85 in 100 were alive: 91
> without high blood pressure, 79 with it. Of the first 13
> years they were alive for 11.8 years on average. Of those who
> started at 70 or older, 12 in 100 had died of heart
> disease 13 years on, 39 of something else, and
> 49 were alive.

"And if I must name an age?" Start the clock at birth instead of at the
examination, and half of those alive at 40 would be dead by about
83.
That takes larger assumptions, and it describes a crowd. No curve says how long
one person has.

We have left out how to carry a curve past the last
day watched ([After the Trial Ends](/lectures/health-economics/survival/)). The course
[Survival Analysis](/lectures/survival-analysis/) takes up
[ratios that change over time](/lectures/survival-analysis/non-proportional/) and
[moving between well, ill and dead](/lectures/survival-analysis/multi-state/). A textbook
goes further.[^6]

The doctor is still looking at the two curves. "People with high pressure died
sooner than others of their age and sex. Would they have lived longer without
it?" Watching cannot say by itself. The next chapter asks the same of
[people who quit smoking](/lectures/statistics/causal/).

{{% lectures/code %}}

``` r
all10 <- summary(all_km, times = 10)$surv
lived <- summary(all_km, rmean = 13)$table[["rmean"]]
c(alive_at_10 = all10, years_of_13 = lived)
```

    alive_at_10 years_of_13 
      0.8491785  11.7945719 

{{% /lectures/code %}}

[^1]: Kaplan, E. L., & Meier, P. (1958). Nonparametric estimation from
    incomplete observations. *Journal of the American Statistical Association*,
    53(282), 457-481. <https://doi.org/10.1080/01621459.1958.10501452>

[^2]: Cox, D. R. (1972). Regression models and life-tables. *Journal of the
    Royal Statistical Society Series B*, 34(2), 187-202.
    <https://doi.org/10.1111/j.2517-6161.1972.tb00899.x>

[^3]: Austin, P. C., Lee, D. S., & Fine, J. P. (2016). Introduction to the
    analysis of survival data in the presence of competing risks. *Circulation*,
    133(6), 601-609. Cancer's hazard ratio for heart death was 0.96, its
    subdistribution hazard ratio 0.82.
    <https://doi.org/10.1161/CIRCULATIONAHA.115.017719>

[^4]: Latouche, A., Allignol, A., Beyersmann, J., Labopin, M., & Fine,
    J. P. (2013). A competing risks analysis should report results on all
    cause-specific hazards and cumulative incidence functions. *Journal of
    Clinical Epidemiology*, 66(6), 648-653.
    <https://doi.org/10.1016/j.jclinepi.2012.09.017>

[^5]: Fine, J. P., & Gray, R. J. (1999). A proportional hazards model for the
    subdistribution of a competing risk. *Journal of the American Statistical
    Association*, 94(446), 496-509.
    <https://doi.org/10.1080/01621459.1999.10474144>

[^6]: Collett, D. (2015). *Modelling Survival Data in Medical Research*.
    Chapman and Hall/CRC. <https://doi.org/10.1201/b18041>. A short, free start:
    Clark, T. G., Bradburn, M. J., Love, S. B., & Altman, D. G. (2003). Survival
    analysis part I. *British Journal of Cancer*, 89(2), 232-238.
    <https://doi.org/10.1038/sj.bjc.6601118>
