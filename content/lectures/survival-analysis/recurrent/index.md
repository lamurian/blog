---
title: It Came Back
description: >-
  The same patient has a fourth serious infection, and counting patients will
  not show it. We count every infection without pretending that one person is
  many, and ask what a count means when some of those counted have died.
date: 2021-11-20T00:00:00.000Z
weight: 120
tags:
  - survival-analysis
  - r
math: true
aliases:
  - /lectures/survival/recurrent/
  - /lectures/survival/recurrent/slide/
params:
  kind: lecture
---


The heart clinic's yearly report comes with a form, and one box on it reads
"Number of patients with infection". The doctor has a patient who has had four
serious infections this year.

"Do I write one," says the doctor, "or four?"

"Count what?" says the statistician. "Patients, or infections? And from when?"

"From the first of January," says the doctor, who now expects
[that question](/lectures/survival-analysis/time-zero/).

Our folder says nothing about what came after an examination, so we turn to a
trial in people whose infections keep coming back. They had **chronic
granulomatous disease**, an uncommon inherited condition in which some white
blood cells cannot make chemicals they need to kill germs.[^1]

In 1989, 128 people with this disease
joined a trial, and 83 of them were under 18. They were
given, by lot, injections of **interferon gamma**, a protein of the immune
system, or dummy injections, three times a week for up to a year. Neither they
nor their doctors knew which. An infection counted if it needed a stay in
hospital and antibiotics given by injection or drip.

{{% lectures/code %}}

``` r
library(survival)
library(ggplot2)
one <- cgd[!duplicated(cgd$id), ] # one row for each patient
c(patients = nrow(one), under_18 = sum(one$age < 18))
```

    patients under_18 
         128       83 

``` r
range(one$random) # dates of joining
```

    [1] "1989-06-07" "1989-12-29"

``` r
had <- tapply(cgd$status, cgd$id, sum) # infections each
table(had, one$treat)
```

       
    had placebo rIFN-g
      0      35     49
      1      18      9
      2       5      4
      3       4      1
      4       1      0
      5       1      0
      7       1      0

``` r
tapply(cgd$status, cgd$treat, sum)
```

    placebo  rIFN-g 
         56      20 

{{% /lectures/code %}}

## Count the first, and stop

The first thing to try is what we know already, the time to the first serious
infection and a [Cox model](/lectures/survival-analysis/cox/) to compare the groups. The trial itself
made this its main question.

With dummy injections 30 of
65 patients had a serious infection, and with
interferon 14 of 63. The hazard
ratio, comparing rates of first infection at any moment, is
0.33 (0.17 to 0.65, a 95% confidence interval).

But after the first infection a patient drops out of this analysis, whatever
happens next. <a href="#tbl-counts" class="quarto-xref">Table 1</a> shows what did happen.

{{% lectures/table id="tbl-counts" %}}

<div class="table-scroll">

| Infections    | Dummy | Interferon |
|:--------------|------:|-----------:|
| None          |    35 |         49 |
| One           |    18 |          9 |
| Two           |     5 |          4 |
| Three or more |     7 |          1 |

</div>

<!--slot-->
Table 1: How many serious infections each patient had while watched.
{{% /lectures/table %}}

The analysis of the first keeps 44 of the
76 infections. A person with 7 of them and a person
with one look the same to it.

{{% lectures/code %}}

``` r
first_rows <- cgd[cgd$enum == 1, ] # up to the first infection
first_fit <- coxph(Surv(tstart, tstop, status) ~ treat,
                   data = first_rows)
first_hr <- ratio(first_fit)
round(first_hr, 2)
```

            2.5 % 97.5 % 
      0.33   0.17   0.65 

``` r
any_one <- tapply(had > 0, one$treat, sum)
any_one
```

    placebo  rIFN-g 
         30      14 

{{% /lectures/code %}}

## How many by today?

The doctor wants to know how many infections a patient has had, on average, by
day 300. Dividing all infections by all patients will not do, because people
were watched for different lengths of time.

[The Shape of Danger](/lectures/survival-analysis/hazard/) met this with a running total,
which divides each event by the number still watched and adds up the shares. There
a person could die once. Here a patient who has had an infection **stays in the
room**, among those watched, ready for the next.

<figure id="fig-five">
<img src="figures/fig-five-1.svg" alt="Five horizontal lines from day 0, patients A to E. Infections are on days 67, 248, 250, 284 for A, 246 and 253 for B and 6 for D. C and E have none. Watching stops on days 347, 383, 91, 301, 198 for A to E." loading="lazy">
<figcaption>Figure 1: Five patients from the dummy group. A filled dot is a serious infection, a bar marks the day we stopped watching. The dotted line is day 300.</figcaption>
</figure>
{{% lectures/walkthrough id="1" %}}
How many infections per patient by day 300, for these five?
<!--slot-->

1.  The five had 7 infections by day 300,
    1.4 each. But C and E stopped being watched
    early, on days 91 and
    198, and calling them free of infection
    after that would be inventing.

2.  On days 6 and 67 all five were
    watched. Each infection adds one fifth.

    2 × 1/5 = 0.40

3.  From day 246 only A, B and D were watched. Each of the
    5 infections from then on adds one third.

    5 × 1/3 = 1.67

4.  Add the two.

    0.40 + 1.67 =
    2.07

{{% lectures/result %}}

About 2.1 infections per patient by day 300, where simply
dividing gives 1.4.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
hit <- sort(five$tstop[five$status == 1 & five$tstop <= 300])
watched <- sapply(hit, function(d) {
  sum(five$tstart < d & five$tstop >= d)
})
rbind(day = hit, watched = watched, share = round(1 / watched, 3))
```

            [,1] [,2]    [,3]    [,4]    [,5]    [,6]    [,7]
    day      6.0 67.0 246.000 248.000 250.000 253.000 284.000
    watched  5.0  5.0   3.000   3.000   3.000   3.000   3.000
    share    0.2  0.2   0.333   0.333   0.333   0.333   0.333

``` r
by_hand <- sum(1 / watched)
by_hand
```

    [1] 2.066667

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This is the **mean cumulative count**, the average number of
infections a patient has had by a given day. It can pass 1, so it is nobody's
risk. <a href="#fig-mcf" class="quarto-xref">Figure 2</a> draws it for everybody.

<figure id="fig-mcf">
<img src="figures/fig-mcf-1.svg" alt="Two rising step curves against days since joining, up to one year. The curve of the dummy group climbs faster throughout and stands at 0.89 infections per patient on day 300. The interferon curve stands at 0.28. Their bands separate after about two months and widen towards the end." loading="lazy">
<figcaption>Figure 2: The average number of serious infections so far, with 95% confidence bands. Patients watched fall from 65 and 63 at the start to 28 and 31 on day 300.</figcaption>
</figure>

By day 300 we estimate 89 serious infections for every 100
patients on dummy injections, and 28 on interferon. That is
61 fewer (95% confidence interval 25 to
97). Counting first infections only, we would say that
49 and 23 in 100 had had one by then.

The curve takes for granted that people who stopped being
watched would have gone on like those who stayed.

{{% lectures/deeper %}}
The count in symbols, and its error
<!--slot-->

Let \(d_j\) infections happen on day <span class="lc-nowrap">\(t_j\),</span> while \(Y_j\) patients are watched.
The estimate of the mean count by day \(t\) is

$$\hat\mu(t) = \sum_{t_j \le t} \frac{d_j}{Y_j}$$

It is the [Nelson-Aalen](/lectures/survival-analysis/hazard/) formula. The difference is
in who is counted in <span class="lc-nowrap">\(Y_j\):</span> an infection does not remove a patient.

The data are written as one row from each infection to the next, as in [He Had
to Live to Get the Heart](/lectures/survival-analysis/time-dependent/). A row runs from
`tstart` to `tstop`, and `status` says whether it ends in an infection.

`survfit` returns the same 2.07, as its cumulative hazard. It also
prints a "survival" curve for such rows. With events that repeat, that curve has
no such meaning. Ignore it.

**The error.** The \(d_j / Y_j\) of different days are not independent, because
the same frail patient turns up in many of them. The variance used here adds up
each patient's pull on the curve over all their days, and then squares. A
[bootstrap](/lectures/statistics/bootstrap/) that draws whole patients, with all
their rows, should agree.

In the dummy group the standard error at day 300 is 0.168 by
patient and 0.168 by bootstrap. Treating the rows as unrelated
gives 0.133, which is too sure.

{{% lectures/code %}}

``` r
fit5 <- survfit(Surv(tstart, tstop, status) ~ 1,
                data = five, id = id)
c(by_hand = by_hand,
  package = summary(fit5, times = 300)$cumhaz)
```

     by_hand  package 
    2.066667 2.066667 

``` r
dummy <- cgd[cgd$treat == "placebo", ]
day <- sort(unique(dummy$tstop[dummy$status == 1 &
                               dummy$tstop <= 300]))
# one line for each infection day, one column for each row
watched <- outer(day, dummy$tstop, "<=") &
  outer(day, dummy$tstart, ">")
hit <- outer(day, dummy$tstop, "==") *
  rep(dummy$status, each = length(day))
who <- match(dummy$id, unique(dummy$id))
n <- max(who)
set.seed(1)
again <- replicate(2000, {
  w <- tabulate(sample(n, replace = TRUE), n)[who] # draws
  sum((hit %*% w) / (watched %*% w))
})
naive <- survfit(Surv(tstart, tstop, status) ~ 1, data = dummy,
                 id = id, robust = FALSE)
errors <- c(by_patient = se[1], bootstrap = sd(again),
            rows_alone = summary(naive, times = 300)$std.chaz)
round(errors, 3)
```

    by_patient  bootstrap rows_alone 
         0.168      0.168      0.133 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# five patients of the dummy group, picked by hand
ids <- c(53, 5, 115, 46, 121)
five <- cgd[cgd$id %in% ids, ]
five$who <- LETTERS[match(five$id, ids)]
five[order(five$who, five$tstart),
     c("who", "tstart", "tstop", "status")]
```

        who tstart tstop status
    97    A      0    67      1
    98    A     67   248      1
    99    A    248   250      1
    100   A    250   284      1
    101   A    284   347      0
    14    B      0   246      1
    15    B    246   253      1
    16    B    253   383      0
    184   C      0    91      0
    83    D      0     6      1
    84    D      6   301      0
    192   E      0   198      0

``` r
level <- paste("Patient", rev(LETTERS[1:5]))
five$name <- factor(paste("Patient", five$who), level)
ends <- five[!duplicated(five$id, fromLast = TRUE), ]
ggplot(five, aes(y = name)) +
  geom_vline(xintercept = 300, linetype = "dotted") +
  geom_segment(aes(x = tstart, xend = tstop, yend = name),
               colour = "grey55", linewidth = 1) +
  geom_point(data = five[five$status == 1, ], aes(x = tstop),
             size = 3.2, colour = "#8a4b00") +
  geom_point(data = ends, aes(x = tstop), shape = "|", size = 6,
             colour = "#161c26") +
  labs(x = "Days since joining", y = NULL)
```

{{% lectures/then %}}
How many infections per patient by day 300, for these five?
{{% /lectures/then %}}

``` r
# with "id", rows of one patient are known to belong together
counts <- survfit(Surv(tstart, tstop, status) ~ treat,
                  data = cgd, id = id)
at300 <- summary(counts, times = 300)
m <- at300$cumhaz
se <- at300$std.chaz # worked out patient by patient
rbind(watched = at300$n.risk, count = m,
      low = m * exp(-1.96 * se / m),
      high = m * exp(1.96 * se / m))
```

                  [,1]       [,2]
    watched 28.0000000 31.0000000
    count    0.8929716  0.2794802
    low      0.6173235  0.1674748
    high     1.2917024  0.4663937

``` r
fewer <- (m[1] - m[2]) + c(0, -1.96, 1.96) * sqrt(sum(se^2))
fewer
```

    [1] 0.6134914 0.2541122 0.9728705

``` r
any_300 <- 1 - summary(survfit(Surv(tstart, tstop, status) ~
  treat, data = first_rows), times = 300)$surv
any_300
```

    [1] 0.4924593 0.2278258

``` r
s <- summary(counts, times = 0:365, extend = TRUE)
drawn <- data.frame(day = s$time, count = s$cumhaz,
  se = s$std.chaz,
  group = ifelse(s$strata == "treat=placebo",
                 "Dummy", "Interferon"))
spread <- ifelse(drawn$count > 0, 1.96 * drawn$se / drawn$count, 0)
drawn$low <- drawn$count * exp(-spread)
drawn$high <- drawn$count * exp(spread)
ggplot(drawn, aes(day, count, colour = group, fill = group)) +
  geom_ribbon(aes(ymin = low, ymax = high), alpha = 0.18,
              colour = NA) +
  geom_line(aes(linetype = group), linewidth = 0.9) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_fill_manual(values = c("#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("longdash", "solid")) +
  labs(x = "Days since joining", y = "Infections per patient",
       colour = NULL, fill = NULL, linetype = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
The count in symbols, and its error
{{% /lectures/then %}}
{{% /lectures/code %}}

## One number for the year

The simplest is a rate, infections divided by time watched, as in
[Eleven Years Later](/lectures/community-epidemiology/cohort/).

With dummy injections there were 56 infections in
51 patient-years, 1.10 a year. With interferon
there were 20 in 52, or
0.39 a year.

That takes infections to come at a level pace. A Cox model makes no such
assumption. At each infection it asks which of the patients then watched it was
likely to be, and a patient who has had one stays among them. This is the
**Andersen-Gill model**.[^2]

Left to itself, the computer treats every stretch between infections as a
different person, and so takes one patient for many. Instead we add up what each
*patient* pulls on the answer before judging how much it could vary, the **robust
error by patient** of [Seven Thousand Answers, Twenty-Five
People](/lectures/statistics/dependence/). Taken as strangers, the interval was
0.20 to 0.56. By patient it is wider, 0.18 to 0.62.

{{% lectures/keynumber %}}
0.33
<!--slot-->

is the rate of serious infections with interferon, as a multiple of the rate with
dummy injections, counting every infection (95% confidence interval
0.18 to 0.62).

{{% /lectures/keynumber %}}

For first infections alone the ratio was 0.33
(0.17 to 0.65), which is the same and hardly less certain. Further infections of the
same people tell us less than new people would. What we gained is "how many".

{{% lectures/deeper %}}
Andersen-Gill in full, and other ways to count
<!--slot-->

Each patient \(i\) has a rate of events at time <span class="lc-nowrap">\(t\),</span>

$$\lambda_i(t) = Y_i(t)\, \lambda_0(t)\, e^{\beta x_i}$$

\(Y_i(t)\) is 1 while the patient is watched, \(x_i\) is 1 with interferon, and
\(\lambda_0(t)\) is left free. The partial likelihood is that of the
[Cox model](/lectures/survival-analysis/cox/), with one factor for each of the
76 events. Andersen and Gill gave the theory in 1982. In its
strict form it assumes that, given the covariates, the past of a patient says
nothing about the next event.

That is a strong assumption. Lin, Wei, Yang and Ying showed that with the robust
error the same estimate is still valid for the *mean* number of events without
it, if the treatment multiplies that mean by one factor throughout. Their example
was this trial.[^3] So read
0.33 as a ratio of mean counts, or of rates averaged over
patients.

**Counting all can change an answer.** A 1977 trial of treatments against
returning bladder tumours found a recurrence in 60, 47 and 47 patients in 100 of
its three groups, a difference that chance could easily produce. The *rate* of
recurrence was lower with one drug, thiotepa, than with dummy treatment, by more
than chance would easily explain.[^4]

With one count for each patient and the time watched, a Poisson regression gives
0.35 (0.21 to 0.58), too sure for the same reason as
before. The negative binomial of [One Child, Thirty
Others](/lectures/statistics/counts/), which lets patients differ, gives
0.36 (0.19 to 0.66). It is a sound choice when only
the totals are known.

**One ratio all year?** If it held all year, data straying from that at least as
far as these would turn up in about 51 studies in
100 (p = 0.51), by the test of [What the Residuals
Say](/lectures/survival-analysis/checks/). With so few events the test can miss a lot.

**For a paper.** "All serious infections were analysed with an Andersen-Gill
model with time since randomisation and robust standard errors clustered on
patient (rate ratio 0.33, 95% confidence interval
0.18 to 0.62). Mean cumulative counts are shown by group." Add how long people
were watched, and why watching stopped.

{{% lectures/code %}}

``` r
library(MASS)
each <- data.frame(n = as.vector(had), treat = one$treat,
  days = as.vector(tapply(cgd$tstop, cgd$id, max)))
poisson <- glm(n ~ treat + offset(log(days)), poisson, each)
negbin <- glm.nb(n ~ treat + offset(log(days)), data = each)
pick <- function(f) {
  exp(c(coef(f)[[2]], confint.default(f)[2, ]))
}
others <- rbind(Poisson = pick(poisson), negbin = pick(negbin))
round(others, 2)
```

                 2.5 % 97.5 %
    Poisson 0.35  0.21   0.58
    negbin  0.36  0.19   0.66

``` r
zph <- cox.zph(ag)
zph
```

           chisq df    p
    treat  0.442  1 0.51
    GLOBAL 0.442  1 0.51

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
years <- tapply(cgd$tstop - cgd$tstart, cgd$treat, sum) / 365.25
infections <- tapply(cgd$status, cgd$treat, sum)
rate <- infections / years
rbind(infections, years, rate)
```

                 placebo     rIFN-g
    infections 56.000000 20.0000000
    years      50.715948 51.8904860
    rate        1.104189  0.3854271

``` r
rate[["rIFN-g"]] / rate[["placebo"]]
```

    [1] 0.349059

``` r
ag <- coxph(Surv(tstart, tstop, status) ~ treat, data = cgd,
            cluster = id) # errors by patient
ag_hr <- ratio(ag)
round(ag_hr, 2)
```

            2.5 % 97.5 % 
      0.33   0.18   0.62 

``` r
as_strangers <- coxph(Surv(tstart, tstop, status) ~ treat,
                      data = cgd) # every row a new person
alone <- ratio(as_strangers)
round(alone, 2)
```

            2.5 % 97.5 % 
      0.33   0.20   0.56 

{{% lectures/then %}}
Andersen-Gill in full, and other ways to count
{{% /lectures/then %}}
{{% /lectures/code %}}

## Which clock, and who is compared?

"Fourth since when?" says the doctor, before the statistician can. **Total
time** runs from the day of joining, as above. **Gap time** restarts at every infection, like
the restarted clock of [From Well to Ill to
Dead](/lectures/survival-analysis/multi-state/).

<figure id="fig-clocks">
<img src="figures/fig-clocks-1.svg" alt="Two panels for one patient. In the upper one a single line runs from day 0 to day 347 with dots at days 67, 248, 250, 284. In the lower one five lines all start at zero. Four end in dots, after 67, 181, 2, 34 days, and the last ends in a bar after 63 days." loading="lazy">
<figcaption>Figure 3: Patient A on two clocks. A dot is an infection, a bar the end of watching. In gap time each wait starts at zero.</figcaption>
</figure>

Andersen-Gill compares a patient having a fourth
infection with everybody watched. Prentice, Williams and Peterson proposed to
compare **like with like**, which means only with those who have had three.[^5] In boxes,
that is a chain of them, no infection, one, two, each arrow with a rate of its
own.

{{% lectures/walkthrough id="2" %}}
Who is in the room for patient A's fourth infection?
<!--slot-->

1.  A's fourth infection came on day 284, 34 days after the third.

2.  Andersen-Gill takes everybody watched on day 284.

    71 patients, 37 on interferon

3.  Like with like on total time takes those watched that day who have had three.

    3 patients, 0 on interferon

4.  Like with like on gap time takes those watched for at least 34 days
    after their third.

    4 patients, 0 on interferon

{{% lectures/result %}}

Like with like leaves a tiny room, and this one can say nothing about
interferon.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
four <- a$tstop[4]                 # day of the fourth
gap <- a$tstop[4] - a$tstart[4]    # days since the third
all_in <- cgd[cgd$tstart < four & cgd$tstop >= four, ]
same_day <- all_in[all_in$enum == 4, ]
same_gap <- cgd[cgd$enum == 4 &
                cgd$tstop - cgd$tstart >= gap, ]
rooms <- sapply(list(all_in, same_day, same_gap), function(d) {
  c(people = nrow(d), interferon = sum(d$treat == "rIFN-g"))
})
rooms
```

               [,1] [,2] [,3]
    people       71    3    4
    interferon   37    0    0

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

By gap time, one ratio for every infection, whatever its number, is
0.42 (0.24 to 0.72). Taken alone it is 0.33 for the first
infection and 0.91 for the second (0.32 to 2.62).

Do **not** tell anyone that interferon stops working after the first infection,
because that interval allows a large benefit and a large harm. And the
44 people in the second round are no longer two groups drawn
by lot. As [When the Ratio Changes](/lectures/survival-analysis/non-proportional/) showed,
later comparisons are among those selected by what happened before.

{{% lectures/code %}}

``` r
a <- five[five$who == "A", ]
panels <- c("Total\ntime", "Gap\ntime")
order_of <- paste("Wait", a$enum)
two <- rbind(
  data.frame(panel = panels[1], y = "All", from = a$tstart,
             to = a$tstop, hit = a$status),
  data.frame(panel = panels[2], y = order_of, from = 0,
             to = a$tstop - a$tstart, hit = a$status))
two$y <- factor(two$y, c(rev(order_of), "All"))
two$panel <- factor(two$panel, panels)
ggplot(two, aes(y = y)) +
  geom_segment(aes(x = from, xend = to, yend = y),
               colour = "grey55", linewidth = 1) +
  geom_point(data = two[two$hit == 1, ], aes(x = to), size = 3,
             colour = "#8a4b00") +
  geom_point(data = two[two$hit == 0, ], aes(x = to),
             shape = "|", size = 6, colour = "#161c26") +
  facet_grid(panel ~ ., scales = "free_y", space = "free_y") +
  labs(x = "Days", y = NULL) +
  theme(strip.text.y = element_text(angle = 0))
```

{{% lectures/then %}}
Who is in the room for patient A's fourth infection?
{{% /lectures/then %}}

``` r
cgd$gap <- cgd$tstop - cgd$tstart
pwp <- coxph(Surv(gap, status) ~ treat + strata(enum),
             data = cgd, cluster = id)
pwp_hr <- ratio(pwp)
round(pwp_hr, 2)
```

            2.5 % 97.5 % 
      0.42   0.24   0.72 

``` r
nth <- lapply(1:2, function(k) {
  d <- cgd[cgd$enum == k, ]
  list(hr = ratio(coxph(Surv(gap, status) ~ treat, data = d)),
       who = table(d$treat))
})
round(rbind(first = nth[[1]]$hr, second = nth[[2]]$hr), 2)
```

                2.5 % 97.5 %
    first  0.33  0.17   0.65
    second 0.91  0.32   2.62

``` r
nth[[2]]$who
```

    placebo  rIFN-g 
         30      14 

{{% /lectures/code %}}

## Some patients are simply unluckier

At the same treatment, a patient who has had an infection is infected again at
2.3 times the rate at which one with none so far gets a first (95%
confidence interval 1.3 to 4.1). "So one
brings on the next," says the doctor.

Or some patients were more prone all along, and the first infection
showed who they were. To see what that alone does, we invent patients by
computer, each with a fixed personal tendency, and let no infection change
anything. The invented treatment multiplies every rate by 0.4, in 500 trials as large
as the real one.

In the middle one of these trials the figure is
2.4. So the 2.3 needs no
chain of cause, though it does not rule one out.

A model can give every patient a tendency of their own, called **frailty**, and
estimate how much tendencies vary.

Here it says that, on the same treatment, one patient in ten has less than
0.1 times the average tendency and one in ten more than
2.2 times, if tendencies are spread as it assumes. The ratio for
interferon, between patients of the same tendency, is 0.35
(0.19 to 0.64).

<figure id="fig-sim">
<img src="figures/fig-sim-1.svg" alt="Four histograms of rate ratios from simulated trials, one under the other, with a line at the true value 0.4. Those for Andersen-Gill and the frailty model centre on the line, near 0.39. Those for the first infection only and for comparison by order centre to the right of it, at 0.46 and 0.47." loading="lazy">
<figcaption>Figure 4: 500 simulated trials, four ways of analysing each. The line is the true ratio, 0.4; the dot above each heap marks its middle.</figcaption>
</figure>

In <a href="#fig-sim" class="quarto-xref">Figure 4</a>, Andersen-Gill and the frailty model centre on the truth. The first
infection alone and the comparison by order land nearer to 1, at
0.46 and 0.47, because the prone are
infected first, and the groups left to compare are no longer alike. Those two
answer other questions. With
errors by patient, the Andersen-Gill interval held the truth in
94 of 100 trials. Treating every stretch as
a new person, it did so in only 88, far from the
promised 95.

{{% lectures/deeper %}}
Frailty, order and the simulation in detail
<!--slot-->

**Frailty.** Each patient gets an unseen multiplier <span class="lc-nowrap">\(Z_i\):</span>

$$\lambda_i(t \mid Z_i) = Z_i\, \lambda_0(t)\, e^{\beta x_i}$$

\(Z_i\) has mean 1 and variance <span class="lc-nowrap">\(\theta\),</span> here with a gamma distribution. It is
a random effect, as in [Patients Belong to
Therapists](/lectures/psychological-statistics/mixed/) and [Who Comes Back Next
Week?](/lectures/psychological-statistics/glmer/). For this trial
\(\hat\theta\) = 0.83. If all patients on the same treatment had
one tendency, data showing at least this much variation between them would turn
up in about 2 studies in 100 (p = 0.02, an
approximate figure).

For a single time to an event, frailty pulls the ratio of groups towards 1 as
time passes. For *counts* it does not: the mean count of a group is the mean of
<span class="lc-nowrap">\(Z\),</span> which is 1, times the same curve. So here the ratio within a tendency and
the ratio of averages are one number, provided that nobody's watching ends for
reasons tied to <span class="lc-nowrap">\(Z\).</span>

**By order.** For the \(k\)th event the hazard is
<span class="lc-nowrap">\(h_{0k}(t)\, e^{\beta x_i}\),</span> with a baseline of its own for each <span class="lc-nowrap">\(k\),</span> and a
patient enters the risk set only after event <span class="lc-nowrap">\(k - 1\).</span> With total time, \(t\)
runs from joining (clock forward); with gap time, from the last event (clock
reset). Rooms for high orders are
tiny, so orders are often pooled from some number on. Wei, Lin and Weissfeld's
approach is different again: everybody is at risk of a second event from the
start.

**Choosing.** Amorim and Cai's tutorial suggests Andersen-Gill when the chance
of an event stays the same however many came before, and comparison by order when
one event raises the chance of the next.

**A large invented trial** checks that the methods recover what they should.

With 3,000 per group, Andersen-Gill gives 0.42, with an
interval that holds the
true 0.4, frailty gives 0.42, and the variance of
the tendencies comes out at 1.00 for a true 1. The first
infection alone still gives 0.48, and the comparison
by order 0.50. More patients do not change what a
method asks.

The frailties were drawn from a gamma distribution, the one the model assumes.
The test is therefore kind to the model.

{{% lectures/code %}}

``` r
own
```

    Call:
    coxph(formula = Surv(tstart, tstop, status) ~ treat + frailty(id), 
        data = cgd)

                  coef se(coef)    se2  Chisq   DF       p
    treatrIFN-g -1.055    0.308  0.264 11.725  1.0 0.00062
    frailty(id)                        57.298 38.1 0.02344

    Iterations: 6 outer, 27 Newton-Raphson
         Variance of random effect= 0.832   I-likelihood = -326.6 
    Degrees of freedom for terms=  0.7 38.1 
    Likelihood ratio test=99  on 38.8 df, p=4e-07
    n= 203, number of events= 76 

``` r
set.seed(3)
large <- analyses(trial(n = 3000))
round(c(exp(large[1:4]), large["spread"]), 2)
```

      first      ag   order frailty  spread 
       0.48    0.42    0.50    0.42    1.00 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
cgd$before <- as.numeric(cgd$enum > 1) # had one already
history <- coxph(Surv(tstart, tstop, status) ~ treat + before,
                 data = cgd, cluster = id)
after <- exp(coef(history))[["before"]]
after_ci <- exp(confint(history))["before", ]
round(c(after, after_ci), 2)
```

            2.5 % 97.5 % 
      2.33   1.34   4.07 

``` r
# SIMULATED: a personal tendency z, mean 1, and nothing else
trial <- function(n = 64, rr = 0.4, spread = 1,
                  base = 1.1 / 365) {
  treat <- rep(0:1, each = n)
  z <- rgamma(2 * n, shape = 1 / spread, scale = spread)
  end <- round(runif(2 * n, 200, 400)) # days watched
  # waits between infections, one row for each patient
  waits <- matrix(rexp(60 * n), 2 * n) / (base * z * rr^treat)
  day <- t(apply(waits, 1, cumsum))
  d <- data.frame(id = c(row(day)), stop = ceiling(c(day)),
                  status = 1)
  d <- d[d$stop < end[d$id] & !duplicated(d[1:2]), ]
  d <- rbind(d, data.frame(id = seq_along(end), stop = end,
                           status = 0))
  d <- d[order(d$id, d$stop), ]
  d$start <- c(0, head(d$stop, -1))
  d$start[!duplicated(d$id)] <- 0
  d$treat <- treat[d$id]
  d
}
analyses <- function(d) {
  d$enum <- ave(d$id, d$id, FUN = seq_along)
  d$gap <- d$stop - d$start
  d$before <- as.numeric(d$enum > 1)
  ag <- coxph(Surv(start, stop, status) ~ treat, d, cluster = id)
  first <- coxph(Surv(stop, status) ~ treat, d[d$enum == 1, ])
  order <- coxph(Surv(gap, status) ~ treat + strata(enum), d,
                 cluster = id)
  own <- coxph(Surv(start, stop, status) ~ treat + frailty(id), d)
  hist <- coxph(Surv(start, stop, status) ~ treat + before, d,
                cluster = id)
  miss <- abs(coef(ag)[[1]] - log(0.4)) / 1.96
  c(first = coef(first)[[1]], ag = coef(ag)[[1]],
    order = coef(order)[[1]], frailty = coef(own)[[1]],
    spread = own$history[[1]]$theta,
    before = coef(hist)[["before"]],
    held_alone = miss < sqrt(ag$naive.var[1, 1]),
    held_patient = miss < sqrt(ag$var[1, 1]))
}
set.seed(2)
sims <- replicate(500, analyses(trial()))
middle <- exp(apply(sims[1:4, ], 1, median))
round(middle, 2)
```

      first      ag   order frailty 
       0.46    0.39    0.47    0.39 

``` r
round(c(spread = median(sims["spread", ]),
        before = exp(median(sims["before", ]))), 2)
```

    spread before 
      0.92   2.36 

``` r
rowMeans(sims[c("held_alone", "held_patient"), ])
```

      held_alone held_patient 
           0.876        0.936 

``` r
own <- coxph(Surv(tstart, tstop, status) ~ treat + frailty(id),
             data = cgd)
own_hr <- ratio(own)
round(own_hr, 2)
```

            2.5 % 97.5 % 
      0.35   0.19   0.64 

``` r
spread <- own$history[[1]]$theta # variance of the tendencies
spread_p <- summary(own)$coefficients["frailty(id)", "p"]
tenth <- qgamma(c(0.1, 0.9), shape = 1 / spread, scale = spread)
round(c(spread = spread, low = tenth[1], high = tenth[2]), 2)
```

    spread    low   high 
      0.83   0.14   2.20 

``` r
ways <- c("First infection only", "Andersen-Gill",
          "By order, gap time", "Frailty")
many <- data.frame(ratio = exp(c(t(sims[1:4, ]))),
  way = factor(rep(ways, each = ncol(sims)), ways))
dots <- data.frame(way = factor(ways, ways), ratio = middle,
                   top = 75)
ggplot(many, aes(ratio)) +
  geom_histogram(bins = 45, fill = "#0f7981", colour = "white") +
  geom_vline(xintercept = 0.4) +
  geom_point(data = dots, aes(ratio, top), size = 3,
             colour = "#8a4b00") +
  scale_x_log10(breaks = c(0.1, 0.2, 0.4, 0.8)) +
  facet_wrap(~way, ncol = 1) +
  labs(x = "Ratio, treated against untreated", y = "Simulated trials")
```

{{% lectures/then %}}
Frailty, order and the simulation in detail
{{% /lectures/then %}}
{{% /lectures/code %}}

## When death ends the count

The infection trial's file records no deaths, and a count means something else
when some of those counted have died. A bladder tumour trial records them. Its patients had
their tumours removed and were watched for recurrences, for up to 64
months.[^6]

Of 116 people watched for any time, 28
died. [From Well to Ill to Dead](/lectures/survival-analysis/multi-state/) showed that
the dead must not be treated as records that merely stopped, and the same holds
for a count. The repair follows the pouring there, so each step of the running total
counts only for the share still alive by then.[^7]

{{% lectures/table id="tbl-death" %}}

<div class="table-scroll">

| Group    | Alive (%) | Dead as unwatched | Death ends it |
|:---------|----------:|------------------:|--------------:|
| Dummy    |        76 |              2.08 |          1.89 |
| Thiotepa |        79 |              1.46 |          1.26 |

</div>

<!--slot-->
Table 2: Bladder trial, recurrences per patient by three years, counted two ways.
{{% /lectures/table %}}

In <a href="#tbl-death" class="quarto-xref">Table 2</a> the difference is modest. It need not be. In a simulation of
two groups, tumours come back at exactly the same rate, once in two years on average, for as
long as a person lives. The only difference is that a harmful drug kills,
25 in 100 a year against 5.

<figure id="fig-death">
<img src="figures/fig-death-1.svg" alt="Two panels of rising curves over four years. In the upper one, dead treated as unwatched, the two groups lie on top of each other and reach about 2 recurrences per patient. In the lower one, death ends the count, the curve of the harmful drug falls clearly below the other, 1.3 against 1.8 at four years." loading="lazy">
<figcaption>Figure 5: A simulated drug that only kills. With death ending the count, it seems to prevent recurrences.</figcaption>
</figure>

With death as the end, people given the harmful drug have
1.3 recurrences each by four years, against
1.8. That is true, since they were dead and had fewer. With the dead as unwatched it is 1.9 and
2.0, which is also useful, because while alive
neither group is better off.

So a count of what came back is read beside a count of who is still alive.

{{% lectures/deeper %}}
Death as the end: the estimator and its checks
<!--slot-->

Let \(\hat S(t)\) be the Kaplan-Meier estimate of being alive. The mean number of
events by time <span class="lc-nowrap">\(t\),</span> with no events possible after death, is estimated by

$$\hat\mu(t) = \sum_{t_j \le t} \hat S(t_j^-)\, \frac{d_j}{Y_j}$$

\(\hat S(t_j^-)\) is the share alive just before <span class="lc-nowrap">\(t_j\).</span> Ghosh and Lin studied
this estimator and its comparisons between groups. It is the counting cousin of
the [competing risks](/lectures/statistics/survival/) and [state
probabilities](/lectures/survival-analysis/multi-state/) of other chapters: death is not
censoring.

In the simulation the truth is known. By four years it is
1.81 and 1.26 with death as the end, and
the estimates are 1.82 and
1.26.

For real data the first running total should match `survfit`, and an interval
for the second comes from drawing whole patients again.

In the dummy group the mean count by 36 months, with death as the end, is
1.89 (1.28 to
2.47, a 95% interval).

**Which file.** The package holds the bladder data three times. We used
`bladder1`, with every recurrence and the deaths. `bladder2` and `bladder` keep
two of the three groups and four recurrences, and count a death as an ordinary
end of watching.

Death may also be linked to tendency: the sicker have more recurrences and die
sooner. Then models that analyse both together, such as joint frailty models,
are needed. They are beyond this course.

{{% lectures/code %}}

``` r
pl <- b[b$treatment == "placebo", ]
pkg <- survfit(Surv(start, stop, status == 1) ~ 1, data = pl,
               id = id)
c(summary(pkg, times = 36)$cumhaz, at36["placebo", "unwatched"])
```

    [1] 2.077782 2.077782

``` r
rows_of <- split(seq_len(nrow(pl)), pl$id)
set.seed(5)
redo <- replicate(1000, {
  draw <- sample(length(rows_of), replace = TRUE)
  d <- pl[unlist(rows_of[draw]), ]
  x <- two_counts(d$start, d$stop, d$status)
  tail(x$ended[x$time <= 36], 1)
})
band <- quantile(redo, c(0.025, 0.975))
round(band, 2)
```

     2.5% 97.5% 
     1.28  2.47 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# every recurrence and death; two people were not watched at all
b <- bladder1[bladder1$stop > bladder1$start, ]
person <- b[!duplicated(b$id, fromLast = TRUE), ]
c(patients = nrow(person), deaths = sum(person$status >= 2),
  recurrences = sum(b$status == 1))
```

       patients      deaths recurrences 
            116          28         189 

``` r
# both running totals: death as "stopped watching", or as the end
two_counts <- function(start, stop, status) {
  t <- sort(unique(stop[status > 0]))
  room <- findInterval(t, sort(start), left.open = TRUE) -
    findInterval(t, sort(stop), left.open = TRUE)
  back <- tabulate(match(stop[status == 1], t), length(t))
  died <- tabulate(match(stop[status >= 2], t), length(t))
  alive <- cumprod(1 - died / room) # share alive after each time
  before <- c(1, head(alive, -1))
  data.frame(time = t, room = room, alive = alive,
             unwatched = cumsum(back / room),
             ended = cumsum(before * back / room))
}
at36 <- t(sapply(c("placebo", "thiotepa"), function(g) {
  d <- b[b$treatment == g, ]
  x <- two_counts(d$start, d$stop, d$status)
  unlist(tail(x[x$time <= 36, ], 1))
}))
round(at36, 2)
```

             time room alive unwatched ended
    placebo    35   19  0.76      2.08  1.89
    thiotepa   36   19  0.79      1.46  1.26

``` r
# SIMULATED: recurrences 0.5 a year while alive, in both groups
group <- function(death_rate, n = 3000) {
  death <- rexp(n, death_rate)
  left <- runif(n, 1, 5) # years until we stop watching
  end <- pmin(death, left)
  rows <- lapply(seq_len(n), function(i) {
    back <- cumsum(rexp(20, 0.5))
    back <- back[back < end[i]]
    data.frame(start = c(0, back), stop = c(back, end[i]),
      status = c(rep(1, length(back)),
                 if (death[i] <= left[i]) 2 else 0))
  })
  d <- do.call(rbind, rows)
  two_counts(d$start, d$stop, d$status)
}
set.seed(4)
usual <- group(0.05)
harmful <- group(0.25)
by4 <- function(x) tail(x[x$time <= 4, ], 1)
truth <- function(h) 0.5 * (1 - exp(-h * 4)) / h
rbind(usual = c(by4(usual)$ended, truth(0.05)),
      harmful = c(by4(harmful)$ended, truth(0.25))) |>
  `colnames<-`(c("estimate", "truth"))
```

            estimate    truth
    usual   1.815445 1.812692
    harmful 1.259125 1.264241

``` r
c(by4(usual)$unwatched, by4(harmful)$unwatched, 0.5 * 4)
```

    [1] 2.000101 1.930703 2.000000

``` r
ways <- c("Dead treated as unwatched", "Death ends the count")
long <- function(x, g) {
  x <- x[x$time <= 4, ]
  data.frame(time = rep(x$time, 2),
    count = c(x$unwatched, x$ended),
    way = factor(rep(ways, each = nrow(x)), ways), group = g)
}
sim2 <- rbind(long(usual, "Usual care"),
              long(harmful, "Harmful drug"))
sim2$group <- factor(sim2$group, c("Usual care", "Harmful drug"))
ggplot(sim2, aes(time, count, colour = group)) +
  geom_line(aes(linetype = group), linewidth = 0.9) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  facet_wrap(~way, ncol = 1) +
  labs(x = "Years", y = "Recurrences per patient", colour = NULL,
       linetype = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
Death as the end: the estimator and its checks
{{% /lectures/then %}}
{{% /lectures/code %}}

## What goes on the form

Each number answers its own question. Choose the question before seeing the
data, or it is tempting to pick the answer.

{{% lectures/table %}}
<div class="table-scroll">

| The question | What answers it |
|:-----------------------------------|:-----------------------------------|
| How long until the first? | Time to the first event |
| How many by a given day? | Mean cumulative count |
| How much does treatment change the rate, over all events? | Andersen-Gill, errors by patient |
| After so many, how soon the next? | Comparison by order, gap time |
| The effect for patients of the same tendency? | Frailty model |

</div>
<!--slot-->
The question decides which number answers it.
{{% /lectures/table %}}

We would choose the mean count with the Andersen-Gill ratio, though we say so
with the file already open.

{{% lectures/takeaway %}}

Counting every serious infection, the rate with interferon was
0.33 times that with dummy injections (95% confidence interval
0.18 to 0.62), and by day 300 there were 89 against
28 infections per 100 patients.

{{% /lectures/takeaway %}}

Those patients were drawn by lot, so the difference can be laid to the
injections. It says nothing about later years or about treatment today.

The doctor crosses out "patients" on the form. In the box goes "4
infections, 1 patient", and under it the question the report is answering, how
many serious infections a patient has had by a given day.

[^1]: The International Chronic Granulomatous Disease Cooperative Study Group
    (1991). A controlled trial of interferon gamma to prevent infection in chronic
    granulomatous disease. *New England Journal of Medicine*, 324(8), 509-516.
    <https://doi.org/10.1056/NEJM199102213240801> The records are in the R
    package `survival` as `cgd`, after Fleming and Harrington's book *Counting
    Processes and Survival Analysis*.

[^2]: Andersen, P. K., & Gill, R. D. (1982). Cox's regression model for
    counting processes: a large sample study. *The Annals of Statistics*, 10(4),
    1100-1120. <https://doi.org/10.1214/aos/1176345976>

[^3]: Lin, D. Y., Wei, L. J., Yang, I., & Ying, Z. (2000). Semiparametric
    regression for the mean and rate functions of recurrent events. *Journal of
    the Royal Statistical Society: Series B*, 62(4), 711-730.
    <https://doi.org/10.1111/1467-9868.00259>

[^4]: Byar, D., & Blackard, C. (1977). Comparisons of placebo, pyridoxine, and
    topical thiotepa in preventing recurrence of stage I bladder cancer.
    *Urology*, 10(6), 556-561. <https://doi.org/10.1016/0090-4295(77)90101-7>

[^5]: Prentice, R. L., Williams, B. J., & Peterson, A. V. (1981). On the
    regression analysis of multivariate failure time data. *Biometrika*, 68(2),
    373-379. <https://doi.org/10.1093/biomet/68.2.373>

[^6]: Amorim, L. D. A. F., & Cai, J. (2015). Modelling recurrent events: a
    tutorial for analysis in epidemiology. *International Journal of
    Epidemiology*, 44(1), 324-333. <https://doi.org/10.1093/ije/dyu222>

[^7]: Ghosh, D., & Lin, D. Y. (2000). Nonparametric analysis of recurrent
    events and death. *Biometrics*, 56(2), 554-562.
    <https://doi.org/10.1111/j.0006-341X.2000.00554.x>
