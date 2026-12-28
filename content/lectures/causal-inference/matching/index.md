---
title: Twins on Paper
description: >-
  A trial of a job programme has a known answer. We hide it, look in a national
  survey for a double of each person who took part, and ask how we would know
  that we had found them.
date: 2022-05-21T00:00:00.000Z
weight: 40
tags:
  - causal-inference
  - confounding
  - r
math: true
aliases:
  - /lectures/causal/matching/
  - /lectures/causal/matching/slide/
params:
  kind: lecture
---


The doctor at the heart clinic wants every patient on the blood pressure medicine
set beside a twin. "The ones who take it and the ones who don't are different
sorts of people," says the doctor. "Find each treated one a twin among the others,
and compare the two."

The statistician from the office upstairs has a question before agreeing. "How
will you know they are the right ones?"

At the clinic nobody could mark your work, because nobody sees what a treated
patient would have done without it ([What If We Did?](/lectures/causal-inference/question/)). So the statistician
brings a file from outside medicine, about job training, in which a lot once gave
the answer. The statistician reads out one number, 1,794 dollars, and
turns the page over. We will match first and look afterwards.

"15,992 people," says the doctor, reading the first page, "and we need doubles
for 185."

{{% lectures/code %}}

``` r
jobs <- read.csv("../../data/jobs.csv")
table(jobs$source, jobs$training)
```

            
                 0     1
      survey 15992     0
      trial    260   185

``` r
trial <- jobs[jobs$source == "trial", ]
means <- tapply(trial$pay_78, trial$training, mean)
means
```

           0        1 
    4554.823 6349.173 

``` r
known <- means[["1"]] - means[["0"]]
known_ci <- t.test(trial$pay_78[trial$training == 1],
                   trial$pay_78[trial$training == 0])$conf.int
c(known, known_ci)
```

    [1] 1794.350  474.018 3114.682

{{% /lectures/code %}}

## A question with a known answer

In the 1970s a programme in the United States, the National Supported Work
Demonstration, gave people who had long had trouble finding work a paid job for
up to a year or a year and a half, as a bridge to ordinary work. In ten places a
lot decided which applicants were offered one.[^1]

Our file holds 445 men from that trial:
185 drawn for the programme and
260 not.[^2] Call the first group the
trainees. In 1978, after the programme, they earned
6,349 US dollars on average and the others
4,555. The difference is the statistician's number,
**1,794 dollars more** (95% confidence interval 474 to
3,115). Because a lot decided, we can read it as what the offer of
a place did for these men.

Now we take the 260 out of the room. Most studies have
no such group, only the treated and a large file of other people. Ours holds
15,992 people from a national survey, the Current
Population Survey, who were in no trial. Robert LaLonde made this swap to test
the methods that economists used to judge such programmes.[^3]

## The obvious comparison is far off

The survey people earned 14,847 dollars in 1978. Set beside
them, the trainees earned **8,498 dollars less**. <a href="#tbl-groups" class="quarto-xref">Table 1</a> shows
why nobody should read that as what the programme did.

{{% lectures/table id="tbl-groups" %}}
<div class="table-scroll">

| Before the programme  | Trainees | Survey |
|:----------------------|---------:|-------:|
| Age in years          |       26 |     33 |
| Married               |      19% |    71% |
| No school degree      |      71% |    30% |
| Recorded as Black     |      84% |     7% |
| Pay in 1975 (dollars) |    1,532 | 13,651 |
| No pay at all in 1975 |      60% |    11% |

</div>
<!--slot-->
Table 1: Averages and shares. The trainees and the survey people differed before the programme began.
{{% /lectures/table %}}

Another group can show what the trainees would have earned without the
programme only if the two are [exchangeable](/lectures/causal-inference/question/), alike in
all that bears on pay. The survey as a whole plainly is not. We want only those
in it who are like our trainees.

{{% lectures/code %}}

``` r
# leave out the trial's untrained: from here on we may not see them
d <- jobs[!(jobs$source == "trial" & jobs$training == 0), ]
d$no_pay_74 <- as.numeric(d$pay_74 == 0)
d$no_pay_75 <- as.numeric(d$pay_75 == 0)
a <- d$training # 1 trainee, 0 survey
y <- d$pay_78
one <- which(a == 1)
other <- which(a == 0)
crude <- mean(y[one]) - mean(y[other])
c(trainees = mean(y[one]), survey = mean(y[other]), gap = crude)
```

     trainees    survey       gap 
     6349.173 14846.743 -8497.570 

``` r
both <- function(x, f) c(f(mean(x[one])), f(mean(x[other])))
pc <- function(x) paste0(in100(x), "%")
rows <- rbind(
  c("Age in years", both(d$age, num)),
  c("Married", both(d$married, pc)),
  c("No school degree", both(d$no_degree, pc)),
  c("Recorded as Black", both(d$black, pc)),
  c("Pay in 1975 (dollars)", both(d$pay_75, num)),
  c("No pay at all in 1975", both(d$no_pay_75, pc)))
knitr::kable(rows, align = "lrr",
             col.names = c("Before the programme", "Trainees",
                           "Survey"))
```

{{% /lectures/code %}}

## A double for each

Take one trainee. Find a survey person who is the same in everything we know,
and let that person's pay stand for what the trainee would have earned. Do it
for every trainee and average the differences. This is **matching**. Its answer
is about the treated, here the trainees, and nobody else.

{{% lectures/walkthrough id="1" %}}
How many doubles does one trainee have?
<!--slot-->

1.  Our trainee is 27, with 12 years of school and a
    degree, unmarried, recorded as Black and not Hispanic, who earned
    358 dollars in 1975.

2.  Of the 15,992 survey people, keep those recorded the same way
    for Black and Hispanic.

    1,176 left

3.  Keep the unmarried, then those with a degree.

    447, then 238

4.  Keep the age, then the years of school.

    9, then 5

5.  Keep those who earned 358 dollars in 1975.

    0

{{% lectures/result %}}

5 survey people match this trainee in everything but pay,
and none of them matches in pay as well.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
ego <- 117 # one trainee, picked by hand
d[ego, c("age", "school", "black", "hispanic", "married",
         "no_degree", "pay_75", "pay_78")]
```

        age school black hispanic married no_degree pay_75 pay_78
    117  27     12     1        0       0         0    358  22163

``` r
steps <- c("black", "hispanic", "married", "no_degree",
           "age", "school", "pay_75")
alike <- rep(TRUE, length(other))
count <- sapply(steps, function(v) {
  alike <<- alike & d[[v]][other] == d[[v]][ego]
  sum(alike)
})
count
```

        black  hispanic   married no_degree       age    school    pay_75 
         1176      1176       447       238         9         5         0 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

<a href="#tbl-exact" class="quarto-xref">Table 2</a> does this for every trainee, adding columns a few at a time.

{{% lectures/table id="tbl-exact" %}}
<div class="table-scroll">

| The double must share | Trainees with one | Their pay against the doubles' |
|:----------------------------|---------------:|--------------------------:|
| Black, Hispanic, married, degree | 185 | 3,240 less |
| and age | 176 | 4,072 less |
| and years of school | 132 | 3,119 less |
| and whether 1974 and 1975 had pay | 73 | 2,353 less |
| and the pay itself | 29 | 3,057 more |

</div>
<!--slot-->
Table 2: The more we ask of a double, the fewer trainees have one.
{{% /lectures/table %}}

Each row speaks of different people.

{{% lectures/code %}}

``` r
exact <- function(columns) {
  kind <- do.call(paste, d[columns])
  usual <- tapply(y[other], kind[other], mean) # pay of each kind
  has <- kind[one] %in% names(usual)
  c(matched = sum(has),
    gap = mean(y[one][has] - usual[kind[one][has]]))
}
first <- c("black", "hispanic", "married", "no_degree")
ladder <- list(first,
  c(first, "age"),
  c(first, "age", "school"),
  c(first, "age", "school", "no_pay_74", "no_pay_75"),
  c(first, "age", "school", "pay_74", "pay_75"))
rungs <- sapply(ladder, exact)
round(rungs)
```

             [,1]  [,2]  [,3]  [,4] [,5]
    matched   185   176   132    73   29
    gap     -3240 -4072 -3119 -2353 3057

``` r
knitr::kable(data.frame(
  c("Black, Hispanic, married, degree", "and age",
    "and years of school", "and whether 1974 and 1975 had pay",
    "and the pay itself"),
  rungs["matched", ], change(rungs["gap", ])),
  col.names = c("The double must share", "Trainees with one",
                "Their pay against the doubles'"),
  align = "lrr")
```

{{% /lectures/code %}}

## One number to measure how far apart

So we need a distance between people.

[If They Had Not Quit](/lectures/statistics/causal/) made one number out of many
columns, the **propensity score**: how likely a person like this was to be
treated. Here we pour the trainees and the survey people into one pile and ask,
from the columns alone, how likely each person is to be a trainee. Two people
with a similar score need not agree in any one column. But among all people with
the same score, the trainees and the others have, on average, the same mix of
columns.[^4] That holds for the true score. Ours is an estimate, so we must
check.

Our score uses every column, and two that mark no pay at all in 1974 or 1975
(<a href="#fig-scores" class="quarto-xref">Figure 1</a>).

<figure id="fig-scores">
<img src="figures/fig-scores-1.svg" alt="Two histograms over a scale of chances from 0.001 to 100 in 100. Top, the 15,992 survey people: most lie below 0.1 in 100 and few above 10. Bottom, the 185 trainees: most lie between 10 and 65 in 100." loading="lazy">
<figcaption>Figure 1: The estimated chance of being a trainee, on a stretched scale. Most survey people are nothing like a trainee. Note the two counts on the left.</figcaption>
</figure>

Half of the survey people have a chance below
0.02 in 100, half of the trainees above
34 in 100. The doubles, if any, hide in the thin right
end of the upper pile. Each trainee now takes the survey person with the nearest
score, the **nearest neighbour**.

{{% lectures/walkthrough id="2" %}}
Who is nearest, and may one person serve twice?
<!--slot-->

1.  Trainee A has a chance of 44.14 in 100 and earned
    9,971 dollars in 1978. For trainee B it is
    43.51 and 10,363. On offer are survey people C
    (43.73), D (45.13) and E
    (42.21).

2.  Take the differences from A's chance. C is nearest.

    0.41, 0.99, 1.93

3.  And from B's. C is nearest again.

    0.22, 1.62, 1.30

4.  If C may serve twice, average A's and B's gaps over C's pay of
    0 dollars.

    (9,971 + 10,363) / 2 =
    10,167

5.  If C may serve once, A, with the higher chance, chooses first. B takes E, who
    earned 581.

    (9,971 + (10,363 − 581)) / 2 =
    9,877

{{% lectures/result %}}

The same five people give a gap of 10,167 or
9,877 dollars.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
# give every trainee the survey people with the nearest score;
# the answer says how much each person counts
match_score <- function(p, a, replace = TRUE, caliper = Inf,
                        first = "high") {
  logit <- qlogis(p) # we measure distance on the log-odds
  one <- which(a == 1)
  other <- which(a == 0)
  spread <- sqrt((var(logit[one]) + var(logit[other])) / 2)
  weight <- numeric(length(p))
  free <- rep(TRUE, length(other))
  turn <- switch(first, high = order(-logit[one]),
                 low = order(logit[one]),
                 random = sample(length(one)))
  for (i in one[turn]) {
    far <- abs(logit[other] - logit[i])
    far[!free] <- Inf
    if (min(far) > caliper * spread) next # nobody near enough
    if (replace) {
      j <- other[far <= min(far) + 1e-12] # all equally near
    } else {
      j <- other[which.min(far)]
      free[match(j, other)] <- FALSE
    }
    weight[j] <- weight[j] + 1 / length(j)
    weight[i] <- 1
  }
  weight
}
# two trainees and three survey people, picked by hand
few <- c(147, 136, 7776, 9416, 5512)
chance <- round(100 * p[few], 2)
data.frame(who = c("A", "B", "C", "D", "E"), chance,
           pay_78 = y[few], row.names = NULL)
```

      who chance pay_78
    1   A  44.14   9971
    2   B  43.51  10363
    3   C  43.73      0
    4   D  45.13      0
    5   E  42.21    581

``` r
again <- match_score(p[few], a[few])
once <- match_score(p[few], a[few], replace = FALSE)
rbind(again, once)
```

          [,1] [,2] [,3] [,4] [,5]
    again    1    1    2    0    0
    once     1    1    1    0    1

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Serving twice is **matching with replacement**. It gets every trainee the
nearest person, at the price of leaning on a few. We may also set a **caliper**,
a largest distance beyond which a trainee gets nobody. Each of these is a
choice, and so is the list of columns behind the score.

{{% lectures/deeper %}}
The recipe in full, and a test where the truth is known
<!--slot-->

Write \(Y^0\) for pay without the programme, \(A\) for being a trainee and
\(X\) for the columns. The target is the effect in those treated (ATT), one of
the crowds of [What If We Did?](/lectures/causal-inference/question/):
<span class="lc-nowrap">\(E[Y^1 - Y^0 \mid A = 1]\).</span> It needs less than the effect in everybody:

- among people with the same <span class="lc-nowrap">\(X\),</span> trainees would, without the programme, have
  fared like the others (exchangeability): \(Y^0\) is independent of \(A\) given
  <span class="lc-nowrap">\(X\);</span>
- every kind of trainee also occurs among the others (positivity):
  <span class="lc-nowrap">\(e(X) < 1\),</span> where
  <span class="lc-nowrap">\(e(X) = \Pr(A = 1 \mid X)\).</span>

With \(M(i)\) the set of nearest neighbours of trainee <span class="lc-nowrap">\(i\),</span> and \(n_1\)
trainees, the estimate is

$$\hat{\tau} = \frac{1}{n_1} \sum_{i:\,A_i = 1} (Y_i - \bar{Y}_{M(i)})$$

\(\bar{Y}_{M(i)}\) is the mean pay of those neighbours. Many survey people share
the same columns and so the same score; we average all who tie. Distance is
taken on the log-odds, <span class="lc-nowrap">\(\log \{e/(1-e)\}\),</span> which stretches the ends of the
scale. A caliper is given in standard deviations of that quantity; 0.2 is a
common choice. Without replacement the order of choosing matters; we start from
the highest score.

No trial sits behind most data, so test the code where you know the truth. Here
are 400 **simulated** studies of 2,000 people with two measured causes of both
treatment and outcome. The true effect in every one is 2.

On average plain subtraction gives 4.24 and matching
2.03, very close to 2. With a third cause that nobody records,
matching gives 2.46. The code finds the truth when the columns
suffice, and no code can tell from the data that they do.

{{% lectures/code %}}

``` r
world <- function(hidden) {
  n <- 2000
  x1 <- rnorm(n)
  x2 <- rbinom(n, 1, 0.5)
  u <- rnorm(n) # a cause that may go unrecorded
  a <- rbinom(n, 1, plogis(-3.5 + x1 + x2 + hidden * u))
  y <- 10 + 2 * x1 + 2 * x2 + 2 * a + 2 * hidden * u +
    rnorm(n, sd = 3)
  p <- fitted(glm(a ~ x1 + x2, binomial))
  w <- match_score(p, a)
  c(plain = mean(y[a == 1]) - mean(y[a == 0]),
    matched = weighted.mean(y[a == 1], w[a == 1]) -
      weighted.mean(y[a == 0], w[a == 0]))
}
set.seed(40)
seen <- rowMeans(replicate(400, world(0)))
unseen <- rowMeans(replicate(400, world(0.5)))
round(rbind(seen, unseen), 2)
```

           plain matched
    seen    4.24    2.03
    unseen  4.61    2.46

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
people <- training ~ age + school + black + hispanic + married +
  no_degree
sets <- list(
  nothing = people,
  one = update(people, . ~ . + pay_75),
  both = update(people, . ~ . + pay_74 + pay_75),
  marks = update(people, . ~ . + pay_74 + pay_75 + no_pay_74 +
                   no_pay_75))
sets$squares <- update(sets$marks, . ~ . + I(age^2) +
  I(school^2) + I(pay_74^2) + I(pay_75^2))
sets$cubes <- update(sets$marks, . ~ . + I(age^2) + I(age^3) +
  I(school^2) + school:pay_74)
score <- function(model, data = d) {
  fitted(glm(model, binomial, data))
}
p <- score(sets$marks)
# lowest, middle and highest chance in 100, by group
round(100 * sapply(split(p, a), quantile, c(0, 0.5, 1)), 4)
```

               0       1
    0%    0.0005  0.0512
    50%   0.0200 33.6173
    100% 63.7511 63.3364

``` r
sum(p[other] < min(p[one]))
```

    [1] 9891

``` r
library(ggplot2)
brown <- "#8a4b00" # trainees, in every figure
teal <- "#0f7981"  # survey people
kinds <- c("Survey people", "Trainees")
piles <- data.frame(chance = 100 * p,
                    who = factor(kinds[a + 1], kinds))
ggplot(piles, aes(chance, fill = who)) +
  geom_histogram(bins = 36) +
  facet_wrap(~who, ncol = 1, scales = "free_y") +
  scale_x_log10(breaks = c(0.001, 0.01, 0.1, 1, 10, 100),
                labels = c("0.001", "0.01", "0.1", "1", "10",
                           "100")) +
  scale_fill_manual(values = c(teal, brown)) +
  labs(x = "Chance of being a trainee (in 100)", y = "People") +
  theme(legend.position = "none")
```

{{% lectures/then %}}
Who is nearest, and may one person serve twice?
{{% /lectures/then %}}
{{% lectures/then %}}
The recipe in full, and a test where the truth is known
{{% /lectures/then %}}
{{% /lectures/code %}}

## Did we find doubles?

A single pair was never meant to agree in every column. Are the chosen survey people, together,
like the trainees? This is **balance**.

For each column we take the gap between the two averages and divide it by the
spread among the trainees. This **standardised difference** puts years and
dollars on one scale. A common rule of thumb calls less than 0.1
negligible.[^5]

{{% lectures/walkthrough id="3" %}}
Are the doubles as often without pay in 1974?
<!--slot-->

1.  Of the trainees, 71 in 100 had no pay in the
    year 1974. The spread of this yes or no is
    0.46.

2.  Before matching, only 12 in 100 survey people
    had none.

    (0.708 −
    0.120) / 0.456 =
    1.29

3.  Match on a score that sees pay only in dollars. Among the doubles,
    45 in 100 had none.

    The gap is 0.57.

4.  Now tell the score who had no pay at all and match again. Among the new
    doubles 69 in 100 had none.

    The gap is 0.04.

{{% lectures/result %}}

The score learned that zero is special only when we told it.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
columns <- c("age", "school", "black", "hispanic", "married",
             "no_degree", "pay_74", "pay_75",
             "no_pay_74", "no_pay_75")
X <- as.matrix(d[columns])
spread <- apply(X[one, ], 2, sd) # among the trainees, always
# standardised differences, trainees minus the others
balance <- function(w, X, a) {
  mean_of <- function(k) {
    colSums(w[a == k] * X[a == k, ]) / sum(w[a == k])
  }
  (mean_of(1) - mean_of(0)) / spread
}
w <- match_score(p, a)
w_plain <- match_score(score(sets$both), a) # no zero marks
before <- balance(rep(1, length(a)), X, a)
plain <- balance(w_plain, X, a)
after <- balance(w, X, a)
round(cbind(before, plain, after), 2)
```

              before plain after
    age        -1.04  0.40  0.03
    school     -0.84 -0.02 -0.05
    black       2.11  0.04  0.01
    hispanic   -0.05  0.07 -0.07
    married    -1.33  0.11  0.00
    no_degree   0.90  0.00  0.01
    pay_74     -2.44  0.02 -0.09
    pay_75     -3.76  0.06  0.00
    no_pay_74   1.29  0.57  0.04
    no_pay_75   1.00  0.17  0.10

``` r
share <- function(w) weighted.mean(X[other, "no_pay_74"], w[other])
shares <- c(trainees = mean(X[one, "no_pay_74"]),
            survey = share(rep(1, length(a))),
            plain = share(w_plain), marked = share(w))
round(shares, 3)
```

    trainees   survey    plain   marked 
       0.708    0.120    0.449    0.692 

``` r
spread[["no_pay_74"]]
```

    [1] 0.4558666

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

<a href="#fig-balance" class="quarto-xref">Figure 2</a> shows every column, before matching and after both tries.

<figure id="fig-balance">
<img src="figures/fig-balance-1.svg" alt="Dot chart of ten columns. Before matching the gaps run from -3.8, for pay in 1975, to 2.1, for being recorded as Black. After matching on the plain score most are near zero, but no pay in 1974 stays at 0.57. After matching on the marked score all ten lie within 0.10 of zero." loading="lazy">
<figcaption>Figure 2: How far the trainees differ from their comparison group, column by column. The dashed lines mark 0.1 either way.</figcaption>
</figure>

With the zeros marked, the largest gap left is
0.099. Do not judge balance with a p-value: throwing pairs
away can make a gap "pass" without making it smaller.

{{% lectures/deeper %}}
Balance beyond the averages, and why not p-values
<!--slot-->

Equal averages can hide unequal spreads. Look at the ratio of variances
(a range of 0.5 to 2 is often asked for), and at squares and products of the
columns.

The variance ratios run from 0.52 to 0.94.
Of 46 squares and products, 10 are off by more than 0.1, the
worst by 0.65. A stricter analyst would not yet be content.

Now the p-value. Match without replacement on the plain score, so that there are
clean pairs, and test the gap in "no pay in 1974". Then keep only 20 trainees
and 20 doubles, drawn by lot, 1,000 times.

With all 185 pairs, the gap is
23 in 100, and if the two groups did not differ in
this at all, one so large would almost never turn up by chance. With 20 pairs
the gap is the same on average, and
70 in 100 of the draws have
p above 0.05. Nothing got better. There was only less to see it with.

{{% lectures/code %}}

``` r
mine <- which(a == 0 & w > 0)
ratio <- sapply(c("age", "school", "pay_74", "pay_75"), function(v) {
  m <- weighted.mean(d[[v]][mine], w[mine])
  var(d[[v]][one]) /
    (sum(w[mine] * (d[[v]][mine] - m)^2) / (sum(w[mine]) - 1))
})
round(ratio, 2)
```

       age school pay_74 pay_75 
      0.52   0.63   0.85   0.94 

``` r
pairs <- combn(columns, 2)
amounts <- c("age", "school", "pay_74", "pay_75")
Z <- cbind(X[, amounts]^2,
           apply(pairs, 2, function(v) X[, v[1]] * X[, v[2]]))
colnames(Z) <- c(paste(amounts, "squared"),
                 paste(pairs[1, ], "x", pairs[2, ]))
Z <- Z[, apply(Z[one, ], 2, sd) > 0]
m1 <- colMeans(Z[one, ])
m0 <- colSums(w[other] * Z[other, ]) / sum(w[other])
deep <- abs(m1 - m0) / apply(Z[one, ], 2, sd)
round(head(sort(deep, decreasing = TRUE), 4), 2)
```

       pay_74 x no_pay_75 no_pay_74 x no_pay_75          age x pay_74 
                     0.65                  0.22                  0.18 
    no_degree x no_pay_75 
                     0.15 

``` r
sum(deep > 0.1)
```

    [1] 10

``` r
pw <- match_score(score(sets$both), a, replace = FALSE)
t1 <- X[one, "no_pay_74"]
t0 <- X[a == 0 & pw == 1, "no_pay_74"]
p_all <- t.test(t1, t0)$p.value
set.seed(41)
few_p <- replicate(1000, {
  u <- sample(t1, 20)
  v <- sample(t0, 20)
  c(p = t.test(u, v)$p.value, gap = mean(u) - mean(v))
})
signif(p_all, 2)
```

    [1] 4.3e-06

``` r
round(c(all = mean(t1) - mean(t0), few = mean(few_p["gap", ]),
        passes = mean(few_p["p", ] > 0.05, na.rm = TRUE)), 2)
```

       all    few passes 
      0.23   0.23   0.70 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The recipe must be settled before anybody looks at pay in 1978, or one can try
recipes until one pleases.[^6] We judged by balance, among recipes that
keep every trainee.

One further check needs no trial. Hide pay in 1975 from the score, match on the
rest, and then look at it. It came before the programme, so good doubles should
agree with their trainees.

The trainees had earned 1,245 dollars less that year than these
doubles, because the score had not been given that year and matching could not
make up for it.

{{% lectures/code %}}

``` r
labels <- c("Age", "Years of school", "Black", "Hispanic",
            "Married", "No degree", "Pay in 1974",
            "Pay in 1975", "No pay in 1974", "No pay in 1975")
tries <- c("Before", "Matched, plain score",
           "Matched, zeros marked")
love <- data.frame(
  what = factor(labels, rev(labels)),
  gap = c(before, plain, after),
  when = factor(rep(tries, each = length(columns)), tries))
ggplot(love, aes(gap, what, shape = when, colour = when)) +
  geom_vline(xintercept = c(-0.1, 0.1), linetype = "dashed") +
  geom_point(size = 3, stroke = 1.2) +
  scale_shape_manual(values = c(1, 4, 16)) +
  scale_colour_manual(values = c("grey45", brown, teal)) +
  guides(shape = guide_legend(ncol = 1),
         colour = guide_legend(ncol = 1)) +
  labs(x = "Gap, in spreads of the trainees", y = NULL,
       shape = NULL, colour = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
Balance beyond the averages, and why not p-values
{{% /lectures/then %}}

``` r
w_hide <- match_score(score(update(people, . ~ . + pay_74 +
                                     no_pay_74)), a)
hidden <- weighted.mean(d$pay_75[one], w_hide[one]) -
  weighted.mean(d$pay_75[other], w_hide[other])
hidden
```

    [1] -1245.006

{{% /lectures/code %}}

## The answer, and the other answers

Our recipe marks the zeros, takes the nearest neighbour with
replacement and keeps every trainee.

Behind the 185 comparisons stand 152 different survey
people, and one of them counts 10 times. The doubles earned
4,636 dollars in 1978, the trainees 6,349.

{{% lectures/keynumber %}}
1,713
<!--slot-->

dollars more for the trainees than for their doubles (95% confidence interval
101 to 3,326). The trial said
1,794.

{{% /lectures/keynumber %}}

That is within 81 dollars of the trial, and we could
stop. But we knew the answer while choosing what to try.
<a href="#fig-changes" class="quarto-xref">Figure 3</a> changes one thing at a time.

<figure id="fig-changes">
<img src="figures/fig-changes-1.svg" alt="Nine estimates of the gain in 1978 pay. Our recipe gives 1713, close to the trial line at 1794. Without pay columns it gives -3384, far below zero. With only 1975 pay 754, with age and pay also squared 2737, and trimmed below 1 in 100 757." loading="lazy">
<figcaption>Figure 3: One choice changed at a time. The line is the trial’s answer, the band its 95% confidence interval.</figcaption>
</figure>

The columns matter most. Leave pay out and the answer is
3,384 dollars less, however neatly the rest
is matched. **Trimming**, here dropping survey people with very low scores and
scoring the rest again, sounds like tidying. It moves the answer to
1,210 or 757. A tight caliper leaves
out only one trainee, who earned more than any other, and takes
318 dollars off.

{{% lectures/deeper %}}
The error of a matched estimate
<!--slot-->

The interval above treats the doubles as a weighted sample. With \(n_1\)
trainees, \(s_1^2\) the variance of their pay, \(w_j\) the number of times
survey person \(j\) serves and \(\bar{y}_w\) the doubles' weighted mean:

$$\begin{aligned}
SE^2 = {} & \frac{s_1^2}{n_1} \\
  & {} + \frac{\sum_j w_j^2 (y_j - \bar{y}_w)^2}{(\sum_j w_j)^2}
\end{aligned}$$

Abadie and Imbens worked out a variance for matching itself.[^7] For the
effect in the treated and one neighbour it adds two parts: how much the pair
differences vary, and a penalty for reuse, with each \(\sigma_j^2\) estimated
from the survey person most like <span class="lc-nowrap">\(j\).</span>

$$\begin{aligned}
V = {} & \frac{1}{n_1^2} \sum_{i:\,A_i=1} (d_i - \hat{\tau})^2 \\
  & {} + \frac{1}{n_1^2} \sum_{j:\,A_j=0} (K_j^2 - K'_j) \, \sigma_j^2
\end{aligned}$$

Here \(d_i\) is the difference for trainee <span class="lc-nowrap">\(i\),</span> \(K_j\) the number of uses of
<span class="lc-nowrap">\(j\),</span> and \(K'_j\) the sum of the squared shares, which differs when people
tie.

The two come to 823 and 743. Neither counts that the score
itself was estimated, or that we tried several recipes. Nor should you use the
plain bootstrap: for nearest-neighbour matching, redrawing the data does not
give the error correctly. Both errors are for the play of chance only.

{{% lectures/code %}}

``` r
logit <- qlogis(p)
nearest <- function(i, pool) {
  far <- abs(logit[pool] - logit[i])
  pool[far <= min(far) + 1e-12]
}
pairs_d <- numeric(length(one))
K <- K2 <- numeric(length(a))
for (k in seq_along(one)) {
  j <- nearest(one[k], other)
  pairs_d[k] <- y[one[k]] - mean(y[j])
  K[j] <- K[j] + 1 / length(j)
  K2[j] <- K2[j] + 1 / length(j)^2
}
sigma2 <- sapply(which(K > 0), function(j) {
  l <- nearest(j, setdiff(other, j))
  length(l) / (length(l) + 1) * (y[j] - mean(y[l]))^2
})
V <- sum((pairs_d - mean(pairs_d))^2) +
  sum((K^2 - K2)[K > 0] * sigma2)
se_ai <- sqrt(V) / length(one)
round(c(weighted = se, abadie_imbens = se_ai))
```

         weighted abadie_imbens 
              823           743 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Six sets of columns, three ways of matching and three of trimming make many
recipes. <a href="#fig-versions" class="quarto-xref">Figure 4</a> shows them all.

<figure id="fig-versions">
<img src="figures/fig-versions-1.svg" alt="Scatter of the largest gap in balance against the gain in pay. Recipes without pay columns, at gaps above 1, give losses of 2,764 to 3,781 dollars. Recipes with pay but poor balance scatter from 304 to 1,952. Recipes with gaps under 0.15 still run from 985 to 2,737." loading="lazy">
<figcaption>Figure 4: All 54 recipes, some of which coincide. To the left, better balance. The horizontal line and band are the trial’s answer. The circled dot is our recipe.</figcaption>
</figure>

The answers run from 3,781 dollars less to
2,737 more. Bad balance is a good reason to throw a recipe away,
but good balance is a weaker reason to trust one. Only 2 recipes
bring every gap under 0.1, and they give
1,185 and 1,713.

{{% lectures/takeaway %}}

Allow 0.15 and there are
13, saying anything from 985 to
2,737. Without the trial we could not have picked among them.

{{% /lectures/takeaway %}}

Economists have read this file in different ways. LaLonde found that many of the methods
tried did not recover the trial's answer. Rajeev Dehejia and Sadek Wahba, with
the part of the trial that we use, got much closer with propensity scores. They
concluded that these work when the groups overlap and what decides who is
treated is measured. Jeffrey Smith and Petra Todd then found such estimates
highly sensitive to the columns and to the choice of people, and no general
solution.[^8] They also point to faults that no column here cures: pay was
measured differently in the two groups, who did not live in the same places.
Our recipes are not theirs, so we settle nothing.

{{% lectures/deeper %}}
Caliper, order, and the trial's untrained
<!--slot-->

Two more dials, both without replacement, on our score and on the one with cubes
of age.

Tightening the caliper from none to 0.005 takes our score
from 1,947, with
185 trainees, to 1,889, with
132. With cubes it goes from
1,188 to 765. The order of choosing
matters less: 200 random orders give 1,932 to
2,056.

A last test brings back the 260. They did not get the
programme, so matching them to the survey should give a gap of zero.

The gap is 258 dollars
less with our score (standard
error 746, so compatible with zero),
4,687
less with no pay columns, and
970
less with squares. In a real
study you have no untrained from a trial. You can look for an outcome that the
treatment cannot have touched, as with pay in 1975.

{{% lectures/code %}}

``` r
widths <- c(Inf, 0.2, 0.1, 0.02, 0.005)
dial <- function(set) {
  t(sapply(widths, function(k) {
    recipe(set, replace = FALSE, caliper = k)
  }))
}
marks <- dial("marks")
cubes <- dial("cubes")
cbind(widths, round(cbind(marks[, 1:2], cubes[, 1:2])))
```

         widths  gap matched  gap matched
    [1,]    Inf 1947     185 1188     185
    [2,]  0.200 1947     185  985     154
    [3,]  0.100 1720     178  941     142
    [4,]  0.020 1710     153  790     133
    [5,]  0.005 1889     132  765     108

``` r
set.seed(42)
orders <- replicate(200, {
  v <- match_score(p, a, replace = FALSE, first = "random")
  weighted.mean(y[one], v[one]) -
    weighted.mean(y[other], v[other])
})
round(range(orders))
```

    [1] 1932 2056

``` r
back <- jobs[!(jobs$source == "trial" & jobs$training == 1), ]
back$training <- as.numeric(back$source == "trial")
back$no_pay_74 <- as.numeric(back$pay_74 == 0)
back$no_pay_75 <- as.numeric(back$pay_75 == 0)
t <- back$training == 1
untrained <- function(model) {
  v <- match_score(score(model, back), back$training)
  m <- weighted.mean(back$pay_78[!t], v[!t])
  c(gap = weighted.mean(back$pay_78[t], v[t]) - m,
    se = sqrt(var(back$pay_78[t]) / sum(t) +
      sum(v[!t]^2 * (back$pay_78[!t] - m)^2) / sum(v[!t])^2))
}
zero <- sapply(sets, untrained)
round(zero)
```

        nothing one both marks squares cubes
    gap   -4687 294  434  -258    -970    78
    se      674 581  591   746     840   859

{{% /lectures/code %}}
{{% /lectures/deeper %}}

A report should say what was matched on and how, how many were matched, how well
they balance, how far the answer moves and what was never measured. Matching cannot reach the last of these, any more than [weighting](/lectures/statistics/causal/) can.

{{% lectures/code %}}

``` r
chosen <- function(x) {
  weighted.mean(x[one], w[one]) - weighted.mean(x[other], w[other])
}
effect <- chosen(y)
used <- w[other][w[other] > 0]
paid <- weighted.mean(y[other], w[other])
c(trainees = mean(y[one]), doubles = paid, effect = effect)
```

    trainees  doubles   effect 
    6349.173 4635.688 1713.485 

``` r
c(people_used = length(used), most_uses = max(used))
```

    people_used   most_uses 
            152          10 

``` r
m <- weighted.mean(y[other], w[other])
se <- sqrt(var(y[one]) / length(one) +
             sum(used^2 * (y[other][w[other] > 0] - m)^2) /
             sum(used)^2)
effect_ci <- effect + c(-1.96, 1.96) * se
round(c(se = se, low = effect_ci[1], high = effect_ci[2]))
```

      se  low high 
     823  101 3326 

``` r
recipe <- function(set, replace = TRUE, caliper = Inf,
                   trim = "none") {
  p <- score(sets[[set]])
  low <- switch(trim, none = 0, lowest = min(p[one]), tiny = 0.01)
  keep <- a == 1 | p >= low # trim survey people below "low"
  if (trim != "none") p <- score(sets[[set]], d[keep, ])
  w <- match_score(p, a[keep], replace, caliper)
  t <- a[keep] == 1
  c(gap = weighted.mean(y[keep][t], w[t]) -
      weighted.mean(y[keep][!t], w[!t]),
    matched = sum(w[t]),
    worst = max(abs(balance(w, X[keep, ], a[keep]))))
}
changes <- rbind(
  "Our recipe" = recipe("marks"),
  "No double serves twice" = recipe("marks", replace = FALSE),
  "Caliper of 0.02" = recipe("marks", caliper = 0.02),
  "Zeros not marked" = recipe("both"),
  "Only 1975 pay" = recipe("one"),
  "No pay columns" = recipe("nothing"),
  "Age and pay\nalso squared" = recipe("squares"),
  "Trimmed below\nevery trainee" = recipe("marks",
                                          trim = "lowest"),
  "Trimmed below\n1 in 100" = recipe("marks", trim = "tiny"))
round(changes, 2)
```

                                      gap matched worst
    Our recipe                    1713.49     185  0.10
    No double serves twice        1946.77     185  0.12
    Caliper of 0.02               1395.18     184  0.10
    Zeros not marked              1757.46     185  0.57
    Only 1975 pay                  753.70     185  0.54
    No pay columns               -3383.57     185  2.11
    Age and pay\nalso squared     2736.81     185  0.14
    Trimmed below\nevery trainee  1210.02     185  0.14
    Trimmed below\n1 in 100        756.68     185  0.21

``` r
ways <- data.frame(
  what = factor(rownames(changes), rev(rownames(changes))),
  gap = changes[, "gap"])
ggplot(ways, aes(gap, what)) +
  annotate("rect", xmin = known_ci[1], xmax = known_ci[2],
           ymin = -Inf, ymax = Inf, fill = "#b4b7ba",
           alpha = 0.4) +
  geom_vline(xintercept = known, linewidth = 0.8) +
  geom_point(size = 3.5, colour = teal) +
  geom_text(aes(label = num(gap),
                hjust = ifelse(gap < known, 1.25, -0.25))) +
  scale_x_continuous(limits = c(-5000, 4200),
                     labels = function(x) num(x)) +
  labs(x = "Gain in 1978 pay (US dollars)", y = NULL)
```

{{% lectures/then %}}
The error of a matched estimate
{{% /lectures/then %}}

``` r
grid <- expand.grid(
  set = names(sets), trim = c("none", "lowest", "tiny"),
  way = c("twice", "once", "caliper"), stringsAsFactors = FALSE)
res <- t(mapply(function(set, trim, way) {
  recipe(set, replace = way == "twice",
         caliper = if (way == "caliper") 0.2 else Inf, trim = trim)
}, grid$set, grid$trim, grid$way, USE.NAMES = FALSE))
grid <- cbind(grid, res)
nrow(grid)
```

    [1] 54

``` r
range(grid$gap)
```

    [1] -3780.631  2736.808

``` r
full <- grid[grid$matched == length(one), ]
head(full[order(full$worst), ], 4)
```

         set trim     way      gap matched      worst
    4  marks none   twice 1713.485     185 0.09903489
    22 marks none    once 1946.768     185 0.11558697
    40 marks none caliper 1946.768     185 0.11558697
    18 cubes tiny   twice 2427.991     185 0.13043172

``` r
near <- grid$gap[grid$worst < 0.15]
c(under_0.1 = sum(grid$worst < 0.1),
  under_0.15 = length(near), low = min(near), high = max(near))
```

     under_0.1 under_0.15        low       high 
        2.0000    13.0000   984.8052  2736.8083 

``` r
groups <- c("No pay columns", "Pay, zeros not marked",
            "Pay, zeros marked")
grid$group <- factor(groups[ifelse(grid$set == "nothing", 1,
  ifelse(grid$set %in% c("one", "both"), 2, 3))], groups)
ggplot(grid, aes(worst, gap)) +
  annotate("rect", ymin = known_ci[1], ymax = known_ci[2],
           xmin = 0.08, xmax = 3, fill = "#b4b7ba", alpha = 0.4) +
  geom_hline(yintercept = known, linewidth = 0.8) +
  geom_vline(xintercept = 0.1, linetype = "dashed") +
  geom_point(aes(shape = group, colour = group), size = 2.6,
             stroke = 1.1) +
  geom_point(data = best, shape = 1, size = 6, stroke = 1.2) +
  scale_shape_manual(values = c(4, 17, 16)) +
  scale_colour_manual(values = c("grey45", brown, teal)) +
  scale_x_log10(breaks = c(0.1, 0.2, 0.5, 1, 2),
                labels = c("0.1", "0.2", "0.5", "1", "2"),
                limits = c(0.08, 3), expand = c(0, 0)) +
  scale_y_continuous(labels = function(x) num(x)) +
  guides(shape = guide_legend(ncol = 1),
         colour = guide_legend(ncol = 1)) +
  labs(x = "Largest gap left in balance",
       y = "Gain in pay (US dollars)",
       shape = NULL, colour = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
Caliper, order, and the trial's untrained
{{% /lectures/then %}}
{{% /lectures/code %}}

## Some have no double

In every column, most trainees have no double. By a score, our recipe found one for all 185, some of
them shared. With a more
elaborate score, no serving twice and the common caliper, 31
trainees find nobody, and
every one of them
had no degree and no pay in 1974. Drop them, and the answer is no longer about
the programme's trainees. It is about the trainees who had a double.

Keeping them by letting survey people serve again leans hard on the few who
resemble them. So for the doctor's twins we would write the recipe down before
anybody looks at an outcome, and report how many patients found nobody.

{{% lectures/code %}}

``` r
cube_p <- score(sets$cubes)
v <- match_score(cube_p, a, replace = FALSE, caliper = 0.2)
alone <- one[v[one] == 0]
paired <- one[v[one] == 1]
look <- c("no_degree", "no_pay_74", "married", "age")
round(rbind(alone = colMeans(X[alone, look]),
            paired = colMeans(X[paired, look])), 2)
```

           no_degree no_pay_74 married   age
    alone       1.00      1.00    0.06 26.35
    paired      0.65      0.65    0.21 25.71

``` r
length(alone)
```

    [1] 31

{{% /lectures/code %}}

[^1]: Manpower Demonstration Research Corporation. *National Supported Work
    Evaluation Study, 1975-1979: Public Use Files*. Inter-university Consortium
    for Political and Social Research (1984).
    <https://doi.org/10.3886/icpsr07865.v2>

[^2]: Dehejia, R. H., & Wahba, S. (1999). Causal effects in
    nonexperimental studies: Reevaluating the evaluation of training programs.
    *Journal of the American Statistical Association*, 94(448), 1053-1062.
    <https://doi.org/10.1080/01621459.1999.10473858> Who is in the file is
    described where Dehejia keeps the data:
    <https://users.nber.org/~rdehejia/nswdata2.html>

[^3]: LaLonde, R. J. (1986). Evaluating the econometric evaluations of
    training programs with experimental data. *American Economic Review*, 76(4),
    604-620.
    <https://econpapers.repec.org/RePEc:aea:aecrev:v:76:y:1986:i:4:p:604-20>

[^4]: Rosenbaum, P. R., & Rubin, D. B. (1983). The central role of the
    propensity score in observational studies for causal effects. *Biometrika*,
    70(1), 41-55. <https://doi.org/10.1093/biomet/70.1.41>

[^5]: Austin, P. C. (2011). An introduction to propensity score methods for
    reducing the effects of confounding in observational studies. *Multivariate
    Behavioral Research*, 46(3), 399-424.
    <https://doi.org/10.1080/00273171.2011.568786> It also gives the advice on a
    caliper of 0.2.

[^6]: Stuart, E. A. (2010). Matching methods for causal inference: A review
    and a look forward. *Statistical Science*, 25(1), 1-21.
    <https://doi.org/10.1214/09-sts313> It also advises against p-values as a
    measure of balance.

[^7]: Abadie, A., & Imbens, G. W. (2006). Large sample properties of
    matching estimators for average treatment effects. *Econometrica*, 74(1),
    235-267. <https://doi.org/10.1111/j.1468-0262.2006.00655.x> On the
    bootstrap: Abadie, A., & Imbens, G. W. (2008). On the failure of the
    bootstrap for matching estimators. *Econometrica*, 76(6), 1537-1557.
    <https://doi.org/10.3982/ecta6474>

[^8]: Smith, J. A., & Todd, P. E. (2005). Does matching overcome LaLonde's
    critique of nonexperimental estimators? *Journal of Econometrics*, 125(1-2),
    305-353. <https://doi.org/10.1016/j.jeconom.2004.04.011> Dehejia replied in
    the same issue: <https://doi.org/10.1016/j.jeconom.2004.04.012>
