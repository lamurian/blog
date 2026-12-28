---
title: What Would Change Our Mind?
description: >-
  The director signs tomorrow and asks how our answer could be wrong. We test
  the comparison on questions with known answers, give hidden causes and
  misreports a size, ask other kinds of study, and put it all on one page.
date: 2022-07-30T00:00:00.000Z
weight: 140
tags:
  - causal-inference
  - confounding
  - study-design
  - r
math: true
aliases:
  - /lectures/causal/sensitivity/
  - /lectures/causal/sensitivity/slide/
params:
  kind: lecture
---


The director has a pen out over the page on the desk and has not yet signed.
"Before I do," says the director, "tell me how this could be wrong."

Ever since the director of this heart clinic
[first asked about a medicine](/lectures/causal-inference/question/), every
number that you bring has had to say what it rests on. The page would add a visit about
weight to the clinic's course for stopping smoking. The director will pay for it
if stopping adds 2 kg or more to a person's weight on average. That line
is the director's own and comes from no study.

Our evidence on smokers is real and old. A national health survey examined US
smokers aged 25 to 74 between 1971 and 1975, and again in 1982. Nobody drew lots
for who stopped.

Of 1,566 smokers weighed both times, 403 had stopped. We weight both
groups to be [alike in nine measured things](/lectures/statistics/causal/). Had all of them
stopped rather than none, we estimate that they would have gained
3.4 kg more (95% confidence interval 2.4 to
4.5). [Machines](/lectures/causal-inference/robust/) said much the same.

That interval allows only for the play of chance. The director's
decision would change if our answer were too high by more than
1.4 kg.

{{% lectures/code %}}

``` r
nhefs <- read.csv("../../data/nhefs.csv") # real people
smokers <- nhefs[!is.na(nhefs$gain), ]    # weighed both times
model_quit <- quit ~ sex + race + age + I(age^2) +
  factor(education) + cigarettes + I(cigarettes^2) +
  years + I(years^2) + exercise + active +
  weight_71 + I(weight_71^2)
chance <- fitted(glm(model_quit, binomial, smokers))
q <- smokers$quit # 1 stopped by 1982, 0 did not
w <- ifelse(q == 1, 1 / chance, 1 / (1 - chance))
# weighted mean of those who stopped, minus that of the others
gap <- function(y, weight = w) {
  weighted.mean(y[q == 1], weight[q == 1]) -
    weighted.mean(y[q == 0], weight[q == 0])
}
# its standard error, taking the weights as given
gap_se <- function(y, weight = w) {
  part <- function(k) {
    v <- weight[q == k]
    z <- y[q == k]
    sum((v * (z - weighted.mean(z, v)))^2) / sum(v)^2
  }
  sqrt(part(1) + part(0))
}
kg <- gap(smokers$gain)
se_kg <- gap_se(smokers$gain)
ci <- kg + c(-1.96, 1.96) * se_kg
round(c(effect = kg, low = ci[1], high = ci[2]), 2)
```

    effect    low   high 
      3.44   2.41   4.47 

{{% /lectures/code %}}

## Weigh the empty bowl

A cook sets the kitchen scales to zero with an empty bowl on them. If they then
read 200 grams, every recipe that day is in doubt.

We can try our comparison the same way. Stopping smoking after 1971 cannot change how tall somebody was in 1971, and we
did not weight on height. A gap in height between the weighted groups, beyond
chance, would mean that something besides stopping tells them apart.

A result that the treatment cannot have touched is a **negative control
outcome**.[^1] Before weighting, those who stopped were
1.1 cm taller. After weighting the gap is 0.3 cm
(95% confidence interval −0.8 to 1.4). The
empty bowl reads close to zero.

That is only a little reassurance, since a bad knee after 1971 has nothing to do
with height and would pass the test.

{{% lectures/code %}}

``` r
tall_crude <- gap(smokers$height, rep(1, nrow(smokers)))
tall <- gap(smokers$height)
tall_ci <- tall + c(-1.96, 1.96) * gap_se(smokers$height)
round(c(as_they_come = tall_crude, weighted = tall,
        low = tall_ci[1], high = tall_ci[2]), 2)
```

    as_they_come     weighted          low         high 
            1.05         0.32        -0.76         1.40 

{{% /lectures/code %}}

## A tonic that does nothing

To see what such tests can catch we need a place where we know the truth, so we
let a computer make up a clinic of 100,000 older people and a winter
tonic that does nothing. Frail people buy it less often and catch more chest
infections, and nobody writes down who is frail.

{{% lectures/table id="tbl-tonic" %}}

<div class="table-scroll">

| Compared              | Looked at                      | Times as often |
|:----------------------|:-------------------------------|---------------:|
| Tonic against none    | Chest infection (our question) |           0.72 |
| Tonic against none    | Broken wrist                   |           0.71 |
| Eye test against none | Chest infection                |           0.66 |

</div>

<!--slot-->
Table 1: Simulated clinic. The truth in all three rows is 1, since neither the tonic nor the eye test does anything.
{{% /lectures/table %}}

The first row of <a href="#tbl-tonic" class="quarto-xref">Table 1</a> looks like good news for the tonic. The other two
spoil it, since no tonic keeps a wrist whole and no eye test stops a cough. The
eye test is a **negative control exposure**, which cannot affect the outcome and
which frail people skip just as they skip the tonic.

Now add a second hidden cause. In homes where somebody smokes, fewer buy the
tonic and more catch chest infections, while wrists break as before. The tonic
now seems to do even better, at 0.60, and the wrists
still say 0.73. Dividing one by the other, which would
have put the first clinic right, gives 0.82 when the
truth is 1. A failed negative control says that something is wrong, and a passed
one says only that this test found nothing.

{{% lectures/deeper %}}
What a negative control must share, and correcting with one
<!--slot-->

Write \(A\) for the treatment, \(Y\) for the outcome, \(L\) for what was
measured and \(U\) for what was not. A negative control **outcome** \(N\) is one
that \(A\) cannot affect, and that depends on the same \(L\) and \(U\) as \(Y\)
as nearly as possible. A negative control **exposure** \(B\) cannot affect
<span class="lc-nowrap">\(Y\),</span> and depends on the same \(L\) and \(U\) as <span class="lc-nowrap">\(A\).</span> A test on a
variable that shares nothing with \(U\) passes and means nothing.

In the invented clinic, frailty triples both the risk of a chest infection and
that of a broken wrist. That is why one ratio can correct the other in
the first world:

$$RR_{\text{corrected}} = \frac{RR_{AY}}{RR_{AN}}$$

Here it gives 1.01. This assumes that \(U\) acts alike on both, on the scale
used, which real data cannot show. Treat such a correction as a second opinion.

In a real study, choose the controls and say what you expect of them before
looking. Give their estimates with intervals, as for height. A wide interval
around no difference is a test that could hardly have failed.

Such a test can also fail.
[Twins on Paper](/lectures/causal-inference/matching/) left pay in 1975, from
before the job programme, out of the matching, and the trainees had earned 1,245
dollars less that year than their supposed doubles. In short, each trainee takes the survey
person with the nearest estimated chance of being a trainee, with pay in 1975
left out of the model.

{{% lectures/code %}}

``` r
seen[["tonic"]] / seen[["wrist"]]
```

    [1] 1.00873

``` r
jobs <- read.csv("../../data/jobs.csv")
d <- jobs[!(jobs$source == "trial" & jobs$training == 0), ]
d$no_pay_74 <- as.numeric(d$pay_74 == 0)
score <- qlogis(fitted(glm(training ~ age + school + black +
  hispanic + married + no_degree + pay_74 + no_pay_74,
  binomial, d)))
trainee <- which(d$training == 1)
other <- which(d$training == 0)
double_pay <- sapply(trainee, function(i) {
  far <- abs(score[other] - score[i])
  mean(d$pay_75[other[far <= min(far) + 1e-12]])
})
mean(d$pay_75[trainee] - double_pay)
```

    [1] -1245.006

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
tonic_world <- function(smoke = FALSE, n = 100000) {
  frail <- rbinom(n, 1, 0.3)
  # someone smokes at home; only in the second world
  home <- rbinom(n, 1, 0.3) * smoke
  tonic <- rbinom(n, 1, 0.5 - 0.3 * frail - 0.25 * home +
                    0.075 * smoke)
  eyes <- rbinom(n, 1, 0.7 - 0.4 * frail) # an eye test
  chest <- rbinom(n, 1, 0.06 * (1 + 2 * frail) * (1 + home))
  wrist <- rbinom(n, 1, 0.02 * (1 + 2 * frail)) # a broken one
  data.frame(tonic, eyes, chest, wrist)
}
# how many times as often with it as without
times <- function(y, a) mean(y[a == 1]) / mean(y[a == 0])
set.seed(1)
one <- tonic_world()
seen <- c(tonic = times(one$chest, one$tonic),
          wrist = times(one$wrist, one$tonic),
          eyes = times(one$chest, one$eyes))
round(seen, 2)
```

    tonic wrist  eyes 
     0.72  0.71  0.66 

``` r
set.seed(1)
two <- tonic_world(smoke = TRUE)
second <- c(tonic = times(two$chest, two$tonic),
            wrist = times(two$wrist, two$tonic))
second["corrected"] <- second[["tonic"]] / second[["wrist"]]
round(second, 2)
```

        tonic     wrist corrected 
         0.60      0.73      0.82 

{{% lectures/then %}}
What a negative control must share, and correcting with one
{{% /lectures/then %}}
{{% /lectures/code %}}

## Give the hidden cause a size

Nobody can prove that there is no hidden cause. The statistician from upstairs asks how big one would need to be. Suppose some smokers had a
health scare, stopped smoking and also gave up heavy work. A doctor might have
seen it in a worried face, but the survey wrote down no such thing. It raises
our answer if it is more common among those who stopped and also adds weight.

{{% lectures/walkthrough id="1" %}}
What hidden cause would bring 3.4 kg down to the line?
<!--slot-->

1.  The hidden cause must account for all that lies above the line.

    3.44 − 2 = 1.44 kg

2.  Say the scare is more common by 20 in 100 among those who
    stopped. What it adds must then be large.

    1.44 / 0.20 = 7.2 kg

3.  Or say that it adds 4 kg. Then it must be far more common among them.

    1.44 / 4 = 0.36

{{% lectures/result %}}

It takes 20 in 100 more with 7.2 kg each, or
36 in 100 more with 4 kg each.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{bias} = d \times g$$

\(d\) is how much more common the cause is, as a share, and \(g\) what it adds
in kilograms.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
short <- kg - line    # kg that must be explained away
share <- 0.20         # more common among those who stopped
worth <- 4            # or: kg that it adds
c(to_explain = short, kg_needed = short / share,
  share_needed = short / worth)
```

      to_explain    kg_needed share_needed 
       1.4406034    7.2030170    0.3601509 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
<figure id="fig-hidden">
<img src="figures/fig-hidden-1.svg" alt="Two falling curves over how much more common a cause is in one group, up to 50 in 100, and the kilograms of weight change that go with it. The lower curve is where 1.4 kg is explained, the upper where 3.4 kg is. All measured things lie well below both: the furthest out are being 50 or older, with 13 in 100 and 3.7 kg, and smoking under 15 a day." loading="lazy">
<figcaption>Figure 1: A hidden cause on the lower curve would bring our answer down to the director’s line, and on the upper curve to nothing. Each dot is something that we did measure, whichever way it pushes.</figcaption>
</figure>

No dot in <a href="#fig-hidden" class="quarto-xref">Figure 1</a>, each a thing that the survey did record, comes near. Age, the strongest, is worth about
0.5 kg by the same product, and all nine together
moved the answer up by 0.9 kg. An unmeasured cause would have
to account for 1.4 kg. To bring the low end of the interval,
2.4 kg, to the line, 0.4 kg would do, about
the size of age.

Such a thing can happen. To show it, we let a computer make up smokers for whom
stopping adds 1.5 kg, below the line, and hid a health scare from
the comparison, which then showed 3.1 kg. That we doubt so large
a cause in the real survey is our own judgement.

{{% lectures/deeper %}}
The formula, its conditions and a fair yardstick
<!--slot-->

The question can also be put for a yes or no, such as gaining more than 10 kg.
After weighting, those who stopped ran 2.9 times the risk of that. The
**E-value** from [If They Had Not Quit](/lectures/statistics/causal/) says that
to explain it all away, a hidden cause tied equally to stopping and to the gain
would need ties of at least 5.2 times.

Let \(U\) be a hidden yes or no that, among people alike in what was measured,
adds \(g\) kg whether or not they stop. If it is found in a share \(p_1\) of
those who stopped and \(p_0\) of the others, then

$$\text{seen} = \text{effect} + g \, (p_1 - p_0)$$

This is the simplest of the bias formulas of VanderWeele and Arah, who give
others for ratios and for causes that act differently in the two
groups.[^2] Both \(d\) and \(g\) are meant *given the measured things*. A cause
that mostly repeats what age already says has little left to add.

In the simulation above, \(d\) is 0.22 and \(g\) is 7, and the
formula gives back the 1.5 kg that we built in.

The dots are a rough yardstick. Each takes one thing alone, cut in two, without
allowing for the others. Another is to leave one measured thing out of the
weighting and see how far the answer moves.

Leaving out one at a time gives 3.3 to
3.7 kg. Things that travel together cover for each other, so
this can make each look weak. Cinelli and Hazlett show why such informal
yardsticks can mislead, and give a formal one for regression.[^3]

{{% lectures/code %}}

``` r
parts <- list(sex = "sex", race = "race", age = c("age",
  "I(age^2)"), education = "factor(education)",
  cigarettes = c("cigarettes", "I(cigarettes^2)"),
  years = c("years", "I(years^2)"), exercise = "exercise",
  active = "active",
  weight = c("weight_71", "I(weight_71^2)"))
without <- sapply(parts, function(out) {
  f <- reformulate(setdiff(unlist(parts), out), "quit")
  p <- fitted(glm(f, binomial, smokers))
  gap(smokers$gain, ifelse(q == 1, 1 / p, 1 / (1 - p)))
})
round(without, 2)
```

           sex       race        age  education cigarettes      years   exercise 
          3.65       3.42       3.29       3.42       3.30       3.41       3.52 
        active     weight 
          3.43       3.32 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
cuts <- with(smokers, cbind(
  "50 or older" = age >= 50,
  "Under 15 a day" = cigarettes < 15,
  "Smoked 30 years" = years >= 30,
  "80 kg or more" = weight_71 >= 80,
  Man = sex == "male", White = race == "white",
  "Most schooling" = education == 5,
  Inactive = active == "inactive",
  "Little exercise" = exercise == "little"))
# for each: imbalance between the groups, and kg that go with it
marks <- data.frame(what = colnames(cuts), t(sapply(
  seq_len(ncol(cuts)), function(j) {
    u <- cuts[, j]
    c(d = mean(u[q == 1]) - mean(u[q == 0]),
      g = coef(lm(smokers$gain ~ q + u))[["uTRUE"]])
  })))
marks$product <- marks$d * marks$g
print(format(marks, digits = 2), row.names = FALSE)
```

                what     d     g product
         50 or older 0.127 -3.71 -0.4699
      Under 15 a day 0.144 -1.31 -0.1879
     Smoked 30 years 0.089 -2.77 -0.2449
       80 kg or more 0.029 -1.70 -0.0493
                 Man 0.080  0.20  0.0157
               White 0.057  0.15  0.0086
      Most schooling 0.055 -0.51 -0.0281
            Inactive 0.022 -0.29 -0.0065
     Little exercise 0.028 -0.67 -0.0186

``` r
crude <- mean(smokers$gain[q == 1]) - mean(smokers$gain[q == 0])
c(as_they_come = crude, weighted = kg)
```

    as_they_come     weighted 
        2.540554     3.440603 

``` r
library(ggplot2)
share_axis <- seq(0.04, 0.5, by = 0.005)
curves <- data.frame(
  d = rep(share_axis, 2),
  g = c(short / share_axis, kg / share_axis),
  to = rep(c("To the line", "To nothing"),
           each = length(share_axis)))
shown <- marks[1:3, ]
ggplot(curves[curves$g <= 12, ], aes(100 * d, g)) +
  geom_line(aes(linetype = to, colour = to), linewidth = 1) +
  geom_point(data = marks, aes(100 * abs(d), abs(g)), size = 2.6) +
  annotate("text", x = c(13.8, 15.6, 10.2), y = c(4.3, 0.8, 2.3),
           hjust = 0, label = shown$what) +
  scale_colour_manual(values = c("To the line" = teal,
                                 "To nothing" = brown)) +
  scale_x_continuous(limits = c(0, 50)) +
  scale_y_continuous(limits = c(0, 12),
                     breaks = c(0, 3, 6, 9, 12)) +
  labs(x = "More common in one group (in 100)",
       y = "Weight change with it (kg)",
       colour = NULL, linetype = NULL) +
  theme(legend.position = "top")
```

``` r
set.seed(2)
m <- 100000 # invented smokers
adds <- 1.5 # kg: what stopping truly adds to them
heft <- 7   # kg: what the hidden health scare adds
scare <- rbinom(m, 1, 0.3)
stop_it <- rbinom(m, 1, 0.2 + 0.2 * scare)
change <- rnorm(m, adds * stop_it + heft * scare, 8)
naive <- mean(change[stop_it == 1]) - mean(change[stop_it == 0])
d_scare <- mean(scare[stop_it == 1]) - mean(scare[stop_it == 0])
round(c(seen = naive, d = d_scare,
        corrected = naive - d_scare * heft), 2)
```

         seen         d corrected 
         3.08      0.22      1.53 

``` r
big <- smokers$gain > 10
risk <- c(stopped = weighted.mean(big[q == 1], w[q == 1]),
          smoking = weighted.mean(big[q == 0], w[q == 0]))
rr <- risk[["stopped"]] / risk[["smoking"]]
round(c(ratio = rr, evalue = rr + sqrt(rr * (rr - 1))), 1)
```

     ratio evalue 
       2.9    5.2 

{{% lectures/then %}}
The formula, its conditions and a fair yardstick
{{% /lectures/then %}}
{{% /lectures/code %}}

## Some who stopped may not have

The survey's "stopped" is only what people said. A review that set self-reports
of smoking against chemical tests found them accurate in most studies, though
not in all.[^4] For a sum by hand we again take a yes or no, who gained
more than 10 kg.

{{% lectures/walkthrough id="2" %}}
What if some who still smoked said they had stopped?
<!--slot-->

1.  As recorded, 97 of 403 who stopped gained that much, and 113 of
    1,163 who did not.

    24.1 − 9.7 =
    14.4 in 100

2.  Say that 5 in 100 of the real smokers said "stopped". The
    recorded smokers are the rest, so divide to find them all, first among those
    who gained and then among those who did not.

    113 / 0.95 = 118.9

    1,050 / 0.95 = 1,105.3

3.  The rest of each row had truly stopped: 91.1 who
    gained and 250.7 who did not. Work out both risks
    again.

    26.6 − 9.7 =
    16.9 in 100

{{% lectures/result %}}

The gap grows from 14.4 to 16.9 in 100. The error
had hidden part of it.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$S = \frac{S_{\text{said}}}{1 - f}$$

\(S\) is the true number still smoking, \(S_{\text{said}}\) the recorded number
and \(f\) the share of them who said that they had stopped.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
big <- smokers$gain > 10
cells <- table(stopped = q, over_10kg = big)
cells
```

           over_10kg
    stopped FALSE TRUE
          0  1050  113
          1   306   97

``` r
lied <- 0.05 # share of those still smoking who said "stopped"
# give the false "stopped" back to the smokers
repair <- function(big_group, lied) {
  smoking <- cells["0", big_group] / (1 - lied)
  c(stopped = sum(cells[, big_group]) - smoking,
    smoking = smoking)
}
risks <- function(yes, no) 100 * yes / (yes + no)
said <- risks(cells[, "TRUE"], cells[, "FALSE"])
fixed <- risks(repair("TRUE", lied), repair("FALSE", lied))
# differential: those who gained claim it three times as often
often <- 3 * lied
uneven <- risks(repair("TRUE", often), repair("FALSE", lied))
rbind(said = said[2:1], fixed = fixed, uneven = uneven)
```

                  1         0
    said   24.06948  9.716251
    fixed  26.63998  9.716251
    uneven 23.50819 10.736610

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That holds when people misreport alike, whatever happened to their weight. If
instead those who gained much claimed it three times as often,
15 in 100, the gap would shrink to 12.8. When
errors [differ between groups](/lectures/community-epidemiology/measurement/), no direction
can be promised.

Nobody knows the true error rate, so we let it be uncertain. We draw a rate
from a believable range, correct the answer in kilograms, add the
play of chance, and do it 10,000 times. This is **probabilistic bias
analysis**.[^5] Then we add a hidden cause, once mild and once gloomy.

<figure id="fig-draws">
<img src="figures/fig-draws-1.svg" alt="Three histograms of corrected weight gain in kilograms, one above the other. With misreporting and chance they centre on 4.0 kg and almost none lies below the line at 2. With a mild hidden cause added they centre on 3.9. With a gloomy one they centre on 3.4 and spread lower, with 9 in 100 below the line." loading="lazy">
<figcaption>Figure 2: 10,000 corrected answers under each of three sets of assumptions. The dashed line is the director’s.</figcaption>
</figure>

Allow for misreports and the typical answer in <a href="#fig-draws" class="quarto-xref">Figure 2</a> rises to
4.0 kg, with 95 in 100 of the draws between
2.8 and 5.5. A mild hidden
cause, pushing either way, hardly moves it. The gloomy one assumes that a hidden
cause has only ever inflated our answer, by as much as
3 kg.

{{% lectures/keynumber %}}
9 in 100
<!--slot-->

of the draws fall below the director's 2 kg under our gloomiest
assumptions.

{{% /lectures/keynumber %}}

This share is our assumptions passed through arithmetic and measures no real
risk of being wrong, so the ranges belong beside it.

{{% lectures/deeper %}}
The bias analysis: model, choices and a check
<!--slot-->

For a yes or no treatment recorded with errors that do not depend on the
outcome, the recorded difference in means is the true one, shrunk:

$$\Delta_{\text{seen}} = (P_1 + P_0 - 1) \, \Delta_{\text{true}}$$

\(P_1\) is the chance that a recorded "stopped" is true, \(P_0\) that a recorded
"smoking" is true. Both follow from the two error rates and the share recorded as
stopped. A draw in which the error rates cannot produce that share would have to
be thrown away: with a quarter recorded as stopped, a false claim rate above a
quarter is impossible. We apply the factor to the weighted difference, which is
an approximation.

The ranges are our choice, not measurements of this survey. False claims run
from 0 to 10 in 100, most often
4, and denials from 0 to 5. Mild hidden
cause: \(d\) from −0.1 to 0.2 and \(g\) from
0 to 8 kg. Gloomy: \(d\) from 0 to 0.3 and \(g\) from 0
to 10 kg.

A check where the truth is known: we let stopping add a set number of kilograms
in invented people, and then let some smokers claim to have stopped.

The truth was 2 kg and 5 in 100 smokers lied. The
comparison shows 1.7 kg, and the correction returns
2.0.

Lash and colleagues advise on when such an analysis is worth doing, which errors
to model, how to choose the ranges and how to present them. We would report
the ranges, their source, the result with and without the play of chance, and which
assumption moves it most. For falling below the line, that is the hidden cause. For a finished analysis,
redraw the people and refit the weights too.

{{% lectures/code %}}

``` r
set.seed(3)
truly <- 2 # kg
truth <- rbinom(100000, 1, 0.22)
gain <- rnorm(100000, truly * truth, 8)
liars <- 0.05
claim <- ifelse(truth == 1, 1, rbinom(100000, 1, liars))
said_gap <- mean(gain[claim == 1]) - mean(gain[claim == 0])
ppv <- mean(truth[claim == 1])
npv <- mean(1 - truth[claim == 0])
round(c(seen = said_gap, corrected = said_gap /
          (ppv + npv - 1)), 2)
```

         seen corrected 
         1.70      1.99 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# a draw between low and high, most often near "mode"
triangle <- function(n, low, mode, high) {
  u <- runif(n)
  left <- (mode - low) / (high - low)
  ifelse(u < left,
         low + sqrt(u * (high - low) * (mode - low)),
         high - sqrt((1 - u) * (high - low) * (high - mode)))
}
set.seed(14)
runs <- 10000
p <- mean(q)                              # recorded as stopped
# our ranges: a choice, not a measurement
lies <- c(low = 0, mode = 0.04, high = 0.10) # smoked, "stopped"
denies <- 0.05                               # stopped, "smoking"
mild_d <- c(-0.1, 0.2)                       # hidden cause
mild_g <- 8                                  # kg, at most
gloom_d <- 0.3
gloom_g <- 10
lie <- triangle(runs, lies[1], lies[2], lies[3])
deny <- runif(runs, 0, denies)
true_p <- (p - lie) / (1 - deny - lie)    # who truly stopped
right1 <- (1 - deny) * true_p / p         # "stopped" is true
right0 <- (1 - lie) * (1 - true_p) / (1 - p) # "smoking" is true
dilution <- right1 + right0 - 1
misread <- rnorm(runs, kg, se_kg) / dilution
mild <- misread - runif(runs, mild_d[1], mild_d[2]) *
  runif(runs, 0, mild_g)
gloomy <- misread - runif(runs, 0, gloom_d) *
  runif(runs, 0, gloom_g)
draws <- list(misread, mild, gloomy)
summary_of <- function(x) {
  c(quantile(x, c(0.5, 0.025, 0.975)), below = mean(x < line))
}
pba <- sapply(draws, summary_of)
colnames(pba) <- c("misread", "mild", "gloomy")
round(pba, 3)
```

          misread  mild gloomy
    50%     4.043 3.863  3.389
    2.5%    2.759 2.257  1.318
    97.5%   5.536 5.503  5.111
    below   0.000 0.012  0.095

``` r
panel <- c("Misreports and chance", "... and a mild hidden cause",
           "... or a gloomy one")
all_draws <- data.frame(
  kg = unlist(draws),
  set = factor(rep(panel, each = runs), panel))
ggplot(all_draws, aes(kg)) +
  geom_histogram(binwidth = 0.2, boundary = 2, fill = teal) +
  geom_vline(xintercept = line, linetype = "dashed") +
  facet_wrap(~set, ncol = 1) +
  labs(x = "Extra weight gain with stopping (kg)", y = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

{{% lectures/then %}}
The bias analysis: model, choices and a check
{{% /lectures/then %}}
{{% /lectures/code %}}

## Ask again, another way

Witnesses who stood in different places are unlikely to err in the same way, so
the health officer looks for studies with other faults. This is
**triangulation**.[^6] One uses the health records, on US adults examined
from 2005 to 2010 and followed for deaths to 2019, of which we need only the
examination.

{{% lectures/table id="tbl-ways" %}}

<div class="table-scroll">

| Study | Finds | Weak spot |
|:------------------------|:------------------------|:---------------------|
| Our follow-up, 1971 to 1982 | 3.4 kg more | no lot, own word |
| US adults seen once | former smokers 6 kg heavier | one moment in time |
| Trials of help to stop | 4.7 kg in a year | no smokers to compare |
| Genes for heavier smoking | smokers with them lighter | not the act of stopping |

</div>

<!--slot-->
Table 2: Four ways in, each with its own weak spot.
{{% /lectures/table %}}

The second row of <a href="#tbl-ways" class="quarto-xref">Table 2</a> compares former with current smokers of the same age
and sex, so illness that makes people stop could hide weight. The third follows
people who stayed off cigarettes for a year, as a test confirmed, with no group
who carried on.[^7]

The fourth uses a [lottery at conception](/lectures/causal-inference/instruments/). A
common gene variant makes smokers smoke more. Among current smokers, each copy
went with a body mass index (weight for height) lower by
0.33 units (95% confidence interval
0.18 to 0.48). Among people
who never smoked there was no clear difference, a negative control built into the
design.[^8]

All four point the same way, and the three given in kilograms lie above the
line. They measure different things, so we do not average them. We know of no
single fault that would produce all four.

{{% lectures/deeper %}}
What the other studies can and cannot carry
<!--slot-->

The comparison in the second row is a straight-line model for body mass index
with age, age squared and sex, on 4,700 current and former
smokers, without the survey's weights. It describes these people and is no
effect of stopping. Nobody was followed, and death removes some from view. Its interval, 5.2 to
7.5 kg, allows for chance alone. It was turned into kilograms
with the mean height of the 1971 smokers.

The figure for trials is for people who quit without treatment:
4.7 kg at 12 months (95% confidence interval
4.0 to 5.4). The trials
themselves drew lots for help to stop, and this pooled figure is a before and
after in those who succeeded.

For never smokers the gene study gives a difference of
0.05 units (95%
confidence interval −0.05 to
0.18). The variant changes how much a smoker smokes, so
the study bears on smoking and weight, not on how much someone gains after
stopping.

Lawlor, Tilling and Davey Smith ask that the expected direction of each study's
bias be stated where possible, and value agreement most when the biases would push
opposite ways. Studies of different length and timing need not agree in
size.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
cohort <- read.csv("../../data/cohort.csv") # real people
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
cohort$high <- with(cohort, sbp >= 140 | dbp >= 90 | treated == 1)
# dead within 9 years of the examination
cohort$dead <- cohort$died == 1 & cohort$months <= 108
ever <- cohort[cohort$smoking %in% c("former", "current") &
                 !is.na(cohort$bmi), ]
ever$former <- as.numeric(ever$smoking == "former")
fit <- lm(bmi ~ former + age + I(age^2) + sex, ever)
# body mass index points into kg, at the smokers' mean height
per_point <- (mean(smokers$height) / 100)^2
heavier <- per_point * c(coef(fit)["former"],
                         confint(fit)["former", ])
round(heavier, 1)
```

    former  2.5 % 97.5 % 
       6.3    5.2    7.5 

``` r
nrow(ever)
```

    [1] 4700

``` r
# published: trials of help to stop (Aubin and others, 2012)
trials <- c(kg = 4.67, low = 3.96, high = 5.38)
# published: genes (Freathy and others, 2011), BMI per variant
current_smokers <- c(0.33, 0.18, 0.48)
never_smokers <- c(0.05, -0.05, 0.18)
```

{{% /lectures/code %}}

## Which question, which design

Before writing, the statistician asks what kind of question this was. After
[the question](/lectures/causal-inference/question/) and
[a drawing of causes](/lectures/causal-inference/diagrams/), the design depends
on how people came to be treated (<a href="#tbl-map" class="quarto-xref">Table 3</a>). Our smokers are in the first row,
and the director's medicine, given visit by visit, is in the fifth.

{{% lectures/table id="tbl-map" %}}
<div class="table-scroll">

| Your situation | Where to look |
|:-----------------------------------|:-----------------------------------|
| You measured why people were treated | [Twins on Paper](/lectures/causal-inference/matching/), [Nobody to Compare With](/lectures/causal-inference/overlap/), [A Machine for the Boring Part](/lectures/causal-inference/robust/) |
| People are missing from the file | [The Missing Rows](/lectures/causal-inference/selection/) |
| A draw or a birthday decided | [Offered Is Not Taken](/lectures/causal-inference/instruments/), [The Sixty-Fifth Birthday](/lectures/causal-inference/threshold/) |
| A rule changed in one place | [The State That Asked Again](/lectures/causal-inference/differences/), [The California That Never Was](/lectures/causal-inference/synthetic/) |
| Treatment changes as the patient does | [The Trial We Could Not Run](/lectures/causal-inference/target-trial/), [The Doctor Reacts](/lectures/causal-inference/time-varying/) |
| The average may not fit your patient | [Better for Whom?](/lectures/causal-inference/heterogeneity/) |

</div>
<!--slot-->
Table 3: A map of the course.
{{% /lectures/table %}}

## One page

> **Question.** How much more would these smokers have gained, over about ten
> years, had all stopped rather than none?
>
> **Answer.** About 3.4 kg (95% confidence interval
> 2.4 to 4.5). Our line is 2 kg.
>
> **It leans on** nine measured things being enough, on people's own word, and on
> who was weighed again. Counting the 63 who were not, the figure is
> 3.5 kg.
>
> **We tried to break it.** Height passed. Misreports unrelated to weight would
> raise the figure. Age, the strongest cause we measured, is worth
> 0.5 kg, and a hidden one would need
> 1.4. If we assume a large one that only ever inflates the figure,
> 9 in 100 corrected answers fall below the line.
> Other kinds of study point the same way.
>
> **What would change our mind.** A hidden cause worth 1.4 kg, or a
> better study of people like ours finding less than the line.
>
> **Decision.** Offer the weight visit. Record weight, check stopping by a test,
> and look again after a year.
>
> **Limits.** These were US smokers of the 1970s, and our patients are others.
> Stopping does far more good than these kilos do harm, so nothing here is a
> reason to keep smoking.

The director says "I can sign that," and does. Then out of the drawer comes the
sheet with the six lines, and under them what the clinic's file gave. "Now the same page for the medicine," says the director.

The doctor has gone back to the consulting room. There the doctor finishes a
prescription and, before handing it over, writes beside it why it was given.
What the doctor sees in a patient and nobody records is the doubt that our old
file can never test, and from today some of it is written down.

[^1]: Lipsitch, M., Tchetgen Tchetgen, E., & Cohen, T. (2010). Negative
    controls: a tool for detecting confounding and bias in observational
    studies. *Epidemiology*, 21(3), 383-388.
    <https://doi.org/10.1097/EDE.0b013e3181d61eeb>

[^2]: VanderWeele, T. J., & Arah, O. A. (2011). Bias formulas for
    sensitivity analysis of unmeasured confounding for general outcomes,
    treatments, and confounders. *Epidemiology*, 22(1), 42-52.
    <https://doi.org/10.1097/EDE.0b013e3181f74493>

[^3]: Cinelli, C., & Hazlett, C. (2020). Making sense of sensitivity:
    extending omitted variable bias. *Journal of the Royal Statistical Society
    Series B*, 82(1), 39-67. <https://doi.org/10.1111/rssb.12348>

[^4]: Patrick, D. L., Cheadle, A., Thompson, D. C., Diehr, P., Koepsell,
    T., & Kinne, S. (1994). The validity of self-reported smoking: a review and
    meta-analysis. *American Journal of Public Health*, 84(7), 1086-1093.
    <https://doi.org/10.2105/AJPH.84.7.1086>

[^5]: Lash, T. L., Fox, M. P., MacLehose, R. F., Maldonado, G., McCandless,
    L. C., & Greenland, S. (2014). Good practices for quantitative bias
    analysis. *International Journal of Epidemiology*, 43(6), 1969-1985.
    <https://doi.org/10.1093/ije/dyu149>

[^6]: Lawlor, D. A., Tilling, K., & Davey Smith, G. (2016). Triangulation
    in aetiological epidemiology. *International Journal of Epidemiology*,
    45(6), 1866-1886. <https://doi.org/10.1093/ije/dyw314>

[^7]: Aubin, H. J., Farley, A., Lycett, D., Lahmek, P., & Aveyard, P.
    (2012). Weight gain in smokers after quitting cigarettes: meta-analysis.
    *BMJ*, 345, e4439. <https://doi.org/10.1136/bmj.e4439>

[^8]: Freathy, R. M., and others (2011). Genetic variation at
    CHRNA5-CHRNA3-CHRNB4 interacts with smoking status to influence body mass
    index. *International Journal of Epidemiology*, 40(6), 1617-1628.
    <https://doi.org/10.1093/ije/dyr077>
