---
title: Does It Work in Budapest?
description: >-
  Letting the computer choose the columns of a model sounds sensible, and it
  finds patterns in pure noise. We choose six beforehand, score the formula
  honestly at home, and send it to three other hospitals to see what survives.
date: 2021-01-30T00:00:00.000Z
weight: 140
tags:
  - regression
  - uncertainty
  - r
math: true
params:
  kind: lecture
---


The doctor is feeling generous. Three other hospitals, in Budapest, in
Switzerland (Zurich and Basel together) and in Long Beach, California, have asked for
help in judging which patients have heart disease. "Send them our formula," says the doctor.

**The statistician**, down from upstairs, looks up. "Which formula?"

No formula has been written yet for the patients in [our
folder](/lectures/statistics/variation/), the 303 examined at the Cleveland
Clinic in the 1980s. The doctor means one that predicts whether a catheter
examination will find disease in the heart's arteries. [Logistic
regression](/lectures/biostatistics/glm/) does this by weighting what is known
about a patient and turning the total into a risk between 0 and 100%. It would
be the first number to leave the building under the clinic's name.

Besides the diagnosis, the folder holds 13 things about each patient, and
somebody has to decide which of them go into the envelope.

{{% lectures/code %}}

``` r
# Real patients, collected in the 1980s (UCI Heart Disease)
home <- read.csv("../../data/cleveland.csv")
away <- read.csv("../../data/hospitals.csv")
ready <- function(d) {
  d$sick <- d$num > 0                # disease: yes or no
  d$nopain <- as.numeric(d$cp == 4)  # no chest pain
  d
}
home <- ready(home)
away <- ready(away)
c(home = nrow(home), table(away$hospital))
```

           home    budapest   longbeach switzerland 
            303         294         200         123 

{{% /lectures/code %}}

## Two reasons to choose a column

That depends on what the formula is for. A forecaster may use whatever
helps to guess tomorrow's rain, a neighbour's aching knee included, while
somebody who wants to prevent rain has no use for the knee.

{{% lectures/table id="tbl-jobs" %}}
<div class="table-scroll">

|  | Explaining | Predicting |
|:-----------------------|:-----------------------|:-----------------------|
| Question | Does this change the outcome? | Who is likely to have it? |
| Choose columns by | knowledge of causes | what helps, and is known in time |
| A weight means | an effect, if the assumptions hold | nothing on its own |

</div>
<!--slot-->
Table 1: What each use asks of a model.
{{% /lectures/table %}}

**Explaining** takes its columns from what we know about causes, so that
[a hidden third thing](/lectures/community-epidemiology/confounding/) does not answer in the
place of the one we ask about, as in [If They Had Not
Quit](/lectures/statistics/causal/). **Predicting** only asks for a good guess
about a new patient.[^1]

In our folder, patients with no chest pain are *more* often diseased than those
with some. Pain does not protect. These people were sent for a catheter
examination, and one without pain may well have been sent for another worrying
sign. A forecast can use the pattern anyway, as long as the next patients are
sent in the same way.

The doctor wants a forecast, with the computer finding the best columns for it.

## Let the computer choose

"Put all 13 in," says the doctor, "and let it throw out whatever is not
significant." This is **stepwise selection**. It starts with everything, removes the column
that adds least, and repeats until each one left seems to pay its way.

The statistician first wants to see it at work where we know the truth, so the
computer makes 100 patients. A coin decides who is "sick", and 20 columns are
random numbers, so there is nothing to find. We select, score the formula on the
same 100 and on 1,000 new made-up patients, and repeat all that 200 times.

The score is the **AUC**, the chance that the formula gives a higher risk to the
sick one of a pair made of one sick and one healthy patient. A coin scores 0.5
and a perfect formula 1.

<figure id="fig-noise">
<img src="figures/fig-noise-1.svg" alt="Two histograms of the AUC, one above the other. On the patients used to choose, the values lie mostly above 0.5, around 0.69. On new patients they crowd tightly around 0.5, marked by a dashed line." loading="lazy">
<figcaption>Figure 1: Simulated. 200 studies of pure noise. The chosen formula seems to work on the patients that chose it, and is a coin toss on new ones.</figcaption>
</figure>

The computer keeps 4 of the 20 columns on
average, and in 71 studies of 100 at least
one would be reported as significant (p below 0.05). On its own patients the formula scores
0.69, which might pass for a modest discovery. On
new patients it scores 0.50 (<a href="#fig-noise" class="quarto-xref">Figure 1</a>). Some
columns of chance happen to lean the same way as the coin, and selection goes
looking for exactly those.

{{% lectures/code %}}

``` r
auc <- function(risk, sick) { # the AUC, from ranks
  n1 <- sum(as.numeric(sick))
  (sum(rank(risk)[sick]) - n1 * (n1 + 1) / 2) / (n1 * sum(!sick))
}
```

``` r
one_study <- function() {
  x <- matrix(rnorm(100 * 20), 100)   # SIMULATED: pure noise
  sick <- runif(100) < 0.5            # a diagnosis by coin toss
  fit <- step(glm(sick ~ ., binomial, data.frame(sick, x)),
              trace = 0)              # stepwise selection
  new_x <- matrix(rnorm(1000 * 20), 1000)
  new_sick <- runif(1000) < 0.5
  p <- coef(summary(fit))[-1, 4]      # p-values of those kept
  c(kept = length(coef(fit)) - 1,
    starred = sum(p < 0.05),
    here = auc(fitted(fit), sick),
    new = auc(predict(fit, data.frame(new_x)), new_sick))
}
```

``` r
set.seed(1)
studies <- replicate(200, one_study())
rowMeans(studies)
```

         kept   starred      here       new 
    3.9800000 1.5300000 0.6946770 0.4990509 

``` r
mean(studies["starred", ] > 0) # at least one "significant"
```

    [1] 0.71

``` r
library(ggplot2)
whom <- c("On the patients used to choose", "On new patients")
scores <- data.frame(
  auc = c(studies["here", ], studies["new", ]),
  on = factor(rep(whom, each = 200), levels = whom))
ggplot(scores, aes(auc)) +
  geom_histogram(binwidth = 0.02, boundary = 0.5) +
  geom_vline(xintercept = 0.5, linetype = "dashed") +
  facet_wrap(~on, ncol = 1) +
  labs(x = "AUC (0.5 is a coin toss)", y = "Studies")
```

{{% /lectures/code %}}

## Ask the same patients twice

"That was noise," says the doctor. "Our columns are real." So we run the selection on the
297 patients with no blank among the 13.

It keeps 9, and the list looks like a finding. Would another
297 patients give the same list? With
[the bootstrap](/lectures/statistics/bootstrap/) we draw 297 from our
own, putting each back before the next draw, and select again, a hundred times.

<figure id="fig-stability">
<img src="figures/fig-stability-1.svg" alt="Horizontal bars for 13 columns. Vessels seen on X-ray is chosen 100 times in 100, type of chest pain 99, thallium scan 97 and sex 93. Cholesterol is chosen 38 times, resting ECG 35, fasting sugar 27 and age 25." loading="lazy">
<figcaption>Figure 2: How often each column is chosen when the same patients are redrawn 100 times. A few always get in. Many come and go.</figcaption>
</figure>

The 100 redraws produce 76 different lists. The vessels seen on X-ray get
in every time (<a href="#fig-stability" class="quarto-xref">Figure 2</a>). Age, a well known risk factor for heart disease,
gets in 25 times. Once the other columns are present it adds
little, and whether it scrapes in depends on who was drawn.

A list chosen this way therefore describes these particular patients as well as
the disease. The p-values of the chosen columns are worked out as if somebody had named them
beforehand. They were kept because they looked strong, so the p-values come out
too small, the intervals too narrow and often the weights too large.

{{% lectures/deeper %}}
Three rules on one scale, and what choosing does to a weight
<!--slot-->

**One scale.** Dropping a column makes the
[deviance](/lectures/biostatistics/glm/), the misfit, rise by some amount
<span class="lc-nowrap">\(D\).</span> The common rules differ only in how much rise they demand before they
keep a column with one weight:

<div class="table-scroll">

| Rule              | Keeps it if \(D\) exceeds | Same as p below |
|:------------------|:--------------------------|:----------------|
| AIC               | 2                         | 0.157           |
| p below 0.05      | 3.84                      | 0.05            |
| BIC, 100 patients | 4.61                      | 0.032           |
| BIC, 303 patients | 5.71                      | 0.017           |

</div>

R's `step()` uses AIC unless told otherwise, which is why it is more generous
than the doctor's "significant". A stricter rule keeps less noise. It also
misses more of what is real.

**The winner's curse.** Take as the truth the six-column formula that the next
section fits, but let age count only half as much, a weak factor. We
simulate 2,000 studies: the same 303 patients, new diagnoses drawn from
these true risks. In each we fit the model and look at the weight of age.

<figure id="fig-curse">
<img src="figures/fig-curse-1.svg" alt="A bell-shaped histogram of 2,000 weights for age, centred on the dashed line that marks the true value. Only the right half is dark, the studies in which age reached p below 0.05, so the average of the dark part lies well above the truth." loading="lazy">
<figcaption>Figure 3: Simulated weights for age. The studies that keep age (dark) are those that happened to see a large one.</figcaption>
</figure>

Across all studies the weight is right on average. Only
16 studies in 100 keep age, and in those it is
2.7 times the truth on average
(<a href="#fig-curse" class="quarto-xref">Figure 3</a>). This is the **winner's curse**, met with small studies in
[Before the First Patient](/lectures/statistics/power/). The usual 95% interval
for age holds the truth in 95 of 100 studies overall, but in
only 84 of those that keep age. A reader only ever sees
the interval of a kept column. For a column with no effect at all, every
interval that comes with p below 0.05 misses the truth.

Honest inference after selection has its own name, **post-selection inference**,
and its own methods. The simple way out is to choose on one set of patients and
estimate on another, at the price of having fewer for each.

{{% lectures/code %}}

``` r
demand <- c(AIC = 2, p05 = qchisq(0.95, 1),
            BIC100 = log(100), BIC303 = log(303))
round(rbind(D = demand,
            p = pchisq(demand, 1, lower.tail = FALSE)), 3)
```

        AIC   p05 BIC100 BIC303
    D 2.000 3.841  4.605  5.714
    p 0.157 0.050  0.032  0.017

``` r
six <- sick ~ age + sex + nopain + thalach + exang + oldpeak
truth <- coef(glm(six, binomial, home))
truth["age"] <- truth["age"] / 2       # our made-up truth
risk <- plogis(drop(model.matrix(six, home) %*% truth))
set.seed(2)
draws <- replicate(2000, {
  d <- home
  d$sick <- runif(nrow(d)) < risk
  s <- coef(summary(glm(six, binomial, d)))["age", ]
  c(weight = s[[1]], se = s[[2]], p = s[[4]])
})
win <- draws["p", ] < 0.05
real <- truth[["age"]]
covered <- abs(draws["weight", ] - real) <= 1.96 * draws["se", ]
c(share_kept = mean(win), truth = real,
  all = mean(draws["weight", ]),
  kept = mean(draws["weight", win]))
```

    share_kept      truth        all       kept 
    0.16200000 0.01932421 0.02010854 0.05232781 

``` r
c(all = mean(covered), kept = mean(covered[win]))
```

          all      kept 
    0.9500000 0.8425926 

``` r
curse <- data.frame(weight = draws["weight", ],
  age = ifelse(win, "kept", "dropped"))
ggplot(curse, aes(weight, fill = age)) +
  geom_histogram(binwidth = 0.005) +
  geom_vline(xintercept = real, linetype = "dashed") +
  scale_fill_manual(values = c("grey75", "#0f7981")) +
  labs(x = "Estimated weight for one year of age",
       y = "Studies", fill = "Age is") +
  theme(legend.position = "top")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
folder <- home[complete.cases(home), ]
folder$nopain <- folder$num <- NULL
for (v in c("cp", "restecg", "slope", "thal")) {
  folder[[v]] <- factor(folder[[v]]) # categories, not numbers
}
everything <- glm(sick ~ ., binomial, folder)
chosen <- step(everything, trace = 0)
formula(chosen)
```

    sick ~ sex + cp + trestbps + thalach + exang + oldpeak + slope + 
        ca + thal

``` r
columns <- attr(terms(everything), "term.labels")
had <- attr(terms(chosen), "term.labels")
```

``` r
set.seed(1)
kept <- replicate(100, {
  redraw <- folder[sample(nrow(folder), replace = TRUE), ]
  fit <- step(glm(sick ~ ., binomial, redraw), trace = 0)
  columns %in% attr(terms(fit), "term.labels")
})
rownames(kept) <- columns
rowSums(kept)                    # times each column is chosen
```

         age      sex       cp trestbps     chol      fbs  restecg  thalach 
          25       93       99       78       38       27       35       64 
       exang  oldpeak    slope       ca     thal 
          54       69       78      100       97 

``` r
sets <- apply(kept, 2, function(k) paste(columns[k], collapse = " "))
length(unique(sets))             # different lists in 100 tries
```

    [1] 76

``` r
plain <- c(age = "Age", sex = "Sex", cp = "Type of chest pain",
  trestbps = "Blood pressure", chol = "Cholesterol",
  fbs = "Fasting sugar", restecg = "Resting ECG",
  thalach = "Highest heart rate", exang = "Exercise pain",
  oldpeak = "ST depression", slope = "ST slope",
  ca = "Vessels on X-ray", thal = "Thallium scan")
bars <- data.frame(column = plain[columns], times = often)
ggplot(bars, aes(times, reorder(column, times))) +
  geom_col() +
  geom_text(aes(label = times), hjust = -0.2) +
  scale_x_continuous(limits = c(0, 115),
                     breaks = c(0, 50, 100)) +
  labs(x = "Times chosen out of 100", y = NULL)
```

{{% lectures/then %}}
Three rules on one scale, and what choosing does to a weight
{{% /lectures/then %}}
{{% /lectures/code %}}

## Choose before you look

Heinze and colleagues, who reviewed these methods, offer rough rules. With fewer
than ten patients of the rarer kind for each weight a model could set, do not
select at all, and never select away a factor known to be strong.[^2] Our 13
columns need 18 weights, since some have several
categories, and we have only
137 sick patients.

So we choose by knowledge, before any result from elsewhere, and keep what we
choose. Six columns, all from a history and an exercise test: age, sex, whether
the patient had no chest pain, the highest heart rate, whether exercise brought
on pain, and the **ST depression** (how far a stretch of the ECG sags during
exercise). Blood pressure, sugar and the resting ECG stay at home.

{{% lectures/table %}}
<div class="table-scroll">

| In the envelope                | Odds of disease multiplied by |
|:-------------------------------|------------------------------:|
| 10 years older                 |                           1.5 |
| Man, not woman                 |                           5.3 |
| No chest pain                  |                           6.5 |
| Highest heart rate 10 beats up |                          0.83 |
| Pain in exercise               |                           2.3 |
| 1 mm more ST depression        |                           1.9 |

</div>
<!--slot-->
The formula. Read it as a forecast, not as six effects.
{{% /lectures/table %}}

Cholesterol stays out, since one hospital recorded it as 0 for everybody. So do
the vessels and the thallium scan, and there the computer's list was in trouble,
because all 9 of its columns are recorded for only
1 of the 294 patients in Budapest,
1 of 200 in Long Beach and
0 in Switzerland.

{{% lectures/code %}}

``` r
six <- sick ~ age + sex + nopain + thalach + exang + oldpeak
fit <- glm(six, binomial, home)
round(coef(fit), 4)
```

    (Intercept)         age         sex      nopain     thalach       exang 
        -2.4108      0.0386      1.6724      1.8642     -0.0192      0.8504 
        oldpeak 
         0.6415 

``` r
round(exp(coef(fit) * c(1, 10, 1, 1, 10, 1, 1)), 2)
```

    (Intercept)         age         sex      nopain     thalach       exang 
           0.09        1.47        5.32        6.45        0.83        2.34 
        oldpeak 
           1.90 

``` r
# How many hospitals' patients could use the stepwise list?
needed <- c("sex", "cp", "trestbps", "thalach", "exang",
            "oldpeak", "slope", "ca", "thal")
table(away$hospital, complete.cases(away[, needed]))
```

                 
                  FALSE TRUE
      budapest      293    1
      longbeach     199    1
      switzerland   123    0

{{% /lectures/code %}}

## The honest score at home

On our own patients the AUC is 0.89. But
they set the weights, like a student who has seen the questions. The flattery is
called **optimism**, and the bootstrap can measure it.

{{% lectures/walkthrough id="1" %}}
How much does the formula flatter itself?
<!--slot-->

1.  Score the formula on the 303 patients who built it.

    0.8896

2.  Redraw 303 patients, build the formula anew, and score it on that
    redraw. Do this 1,000 times and average.

    0.8955

3.  Score each new formula on our real patients, and average again.

    0.8861

4.  The difference is the flattery.

    0.8955 − 0.8861 =
    0.0094

5.  Take it off our own score.

    0.8896 − 0.0094 =
    0.8802

{{% lectures/result %}}

The honest home score is an AUC of about 0.88.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
apparent <- auc(fitted(fit), home$sick)
set.seed(3)
boot <- replicate(1000, {
  redraw <- home[sample(nrow(home), replace = TRUE), ]
  again <- glm(six, binomial, redraw)
  lp <- predict(again, home) # log-odds for our own patients
  c(own = auc(fitted(again), redraw$sick),
    ours = auc(lp, home$sick),
    slope = coef(glm(home$sick ~ lp, binomial))[[2]])
})
gain <- mean(boot["own", ] - boot["ours", ])
rowMeans(boot)
```

          own      ours     slope 
    0.8954935 0.8861139 0.9365043 

``` r
c(apparent = apparent, optimism = gain,
  corrected = apparent - gain)
```

       apparent    optimism   corrected 
    0.889629760 0.009379574 0.880250186 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

It is small, because six columns are few for 303
patients.[^3] The redraws also say that the weights are a touch too
bold: multiplying them by 0.94 would serve new
patients like these better. This is **shrinkage**. The doctor will not wait, and posts the
formula as it came out.

{{% lectures/deeper %}}
Optimism in full, two ways to shrink, and how many patients
<!--slot-->

**The algorithm**, as Harrell and colleagues use it for any score <span class="lc-nowrap">\(S\),</span> such as
the AUC or a calibration slope:

1.  Do all the modelling on the data. Its score on the same data is the apparent
    score.
2.  Draw a bootstrap sample. Repeat **every** step of the modelling on it,
    including any selection of columns.
3.  Score that model on the bootstrap sample and on the original data. The
    difference is one estimate of optimism.
4.  Repeat many times, average, and subtract from the apparent score.

$$S_{\text{honest}} = S_{\text{apparent}} - \frac{1}{B}\sum_{b=1}^{B} (S_{b,b} - S_{b,0})$$

\(S_{b,b}\) is the score of model \(b\) on its own sample, \(S_{b,0}\) on the
original patients, and \(B\) the number of samples. It estimates how the formula
would do on new patients **from the same source**, and says nothing about
Budapest.

**Uniform shrinkage** multiplies every weight by the average slope \(s\) and
then sets the intercept again, so that the average risk is right.
**Ridge** regression instead charges a price for large weights while fitting,
the price chosen by cross-validation. The
[lasso](/lectures/artificial-intelligence/algorithms/) charges differently and
sets some weights to zero, which is selection again.

With this few columns the three tell the same story; ridge pulls a little
harder.

**How many patients.** Riley and colleagues ask for three things: an expected
shrinkage of at least 0.9, little difference between the apparent and the
corrected share of explained variation, and an overall risk known to within
0.05. For the first,

$$n = \frac{P}{(S - 1) \ln (1 - R^2 / S)}$$

\(P\) is the number of weights, \(S\) the target of 0.9 and \(R^2\) the
expected Cox-Snell share of explained variation. With nothing to go on, they
suggest 15% of the largest value it can reach.

Even six weights are a lot to ask of these patients. With no earlier work to go
on, the rule asks for about 450, and we have 303.[^4] Even knowing
now that the formula is strong, it would want about 380, to pin down the overall
share with disease.

The second asks for less shrinkage than 0.9 in the cautious case, so the first
decides: 451 patients for six weights and
1,352 for all 18. With the strength that the six turned
out to have, the first two would be met by
120 patients, and the third,
382, decides.

{{% lectures/code %}}

``` r
s <- mean(boot["slope", ])
X <- model.matrix(six, home)[, -1]
lp <- drop(X %*% coef(fit)[-1])
a <- coef(glm(home$sick ~ offset(s * lp), binomial))[[1]]
library(glmnet)
set.seed(4)
ridge <- cv.glmnet(X, home$sick, family = "binomial", alpha = 0)
round(cbind(plain = coef(fit), shrunk = c(a, s * coef(fit)[-1]),
            ridge = coef(ridge, s = "lambda.min")[, 1]), 3)
```

                 plain shrunk  ridge
    (Intercept) -2.411 -2.270 -1.685
    age          0.039  0.036  0.030
    sex          1.672  1.566  1.281
    nopain       1.864  1.746  1.521
    thalach     -0.019 -0.018 -0.017
    exang        0.850  0.796  0.810
    oldpeak      0.641  0.601  0.520

``` r
phi <- mean(home$sick)
biggest <- 1 - (phi^phi * (1 - phi)^(1 - phi))^2
r2 <- 0.15 * biggest
need <- function(P, r2, S = 0.9) P / ((S - 1) * log(1 - r2 / S))
r2_ours <- 1 - exp((deviance(fit) - fit$null.deviance) / nrow(home))
# the shrinkage that the second request asks for
second <- function(r2) r2 / (r2 + 0.05 * biggest)
overall <- (1.96 / 0.05)^2 * phi * (1 - phi)
ceiling(c(six = need(6, r2), all18 = need(18, r2),
          hindsight_1 = need(6, r2_ours),
          hindsight_2 = need(6, r2_ours, second(r2_ours)),
          overall_risk = overall))
```

             six        all18  hindsight_1  hindsight_2 overall_risk 
             451         1352           96          120          382 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## Three envelopes come back

Testing a finished formula on patients from elsewhere, with no weight changed,
is **external validation**. These are real patients too, from the 1980s, and
their collectors made this journey first.[^5]

{{% lectures/table %}}
<div class="table-scroll">

| Hospital         | Used | Left out | With disease |
|:-----------------|-----:|---------:|-------------:|
| Cleveland (home) |  303 |        0 |          46% |
| Budapest         |  293 |        1 |          36% |
| Switzerland      |  117 |        6 |          93% |
| Long Beach       |  144 |       56 |          79% |

</div>
<!--slot-->
Who came, and who had to stay out for a blank.
{{% /lectures/table %}}

We look first at whether the formula still **ranks** patients, putting the sick
above the healthy.

<figure id="fig-auc">
<img src="figures/fig-auc-1.svg" alt="Four points with horizontal intervals. Cleveland 0.89 and Budapest 0.89 sit high and close together. Long Beach 0.73 is clearly lower. Switzerland, 0.75, has a very wide interval from 0.54 to 0.93." loading="lazy">
<figcaption>Figure 4: AUC of the one formula in four places, with 95% bootstrap intervals. Home is scored on its own patients, so it flatters.</figcaption>
</figure>

In Budapest it ranks as well as at home, and in Long Beach clearly worse.
Switzerland shows 0.75, but only
8 of its patients are healthy, and the interval is so
wide that we can say little.

Ranking well is not enough, because a patient is told a percentage. Among
patients given a risk of 40%, about 40 in 100 should have the disease. This is
called **calibration**, which
[ranking cannot see](/lectures/artificial-intelligence/evaluation/).

<figure id="fig-calib">
<img src="figures/fig-calib-1.svg" alt="Four panels of predicted against observed share with disease. Cleveland and Budapest: the points follow the diagonal. Switzerland: all four points lie far above it, the observed share being 85% or more in every group. Long Beach: the points climb much less steeply than the diagonal, above it at low predicted risk and close to or below it at high risk." loading="lazy">
<figcaption>Figure 5: Each hospital’s patients in four equal groups, from low to high predicted risk, with 95% intervals. On the dashed line, promise and reality agree.</figcaption>
</figure>

Budapest comes out fairly well: 40% predicted on average,
36% with disease. Switzerland does not.

{{% lectures/keynumber %}}
70%
<!--slot-->

is the average risk the formula gave the Swiss patients. The share who had the
disease was 93%.

{{% /lectures/keynumber %}}

Long Beach looks fine on average, with
80% predicted and 79%
observed. In <a href="#fig-calib" class="quarto-xref">Figure 5</a>, though, its points climb far less steeply than the
dashed line. The number for this is the **calibration slope**, where 1 is just
right and below 1 means that the formula sounds surer than it should. It is 0.93 in Budapest,
0.56 in Long Beach and, very roughly,
0.63 in Switzerland.

Shrinking it before it left would have moved the three slopes to about
1.00,
0.68 and
0.60. Shrinking repairs only what our own fitting did.

{{% lectures/takeaway %}}

At home the formula's AUC is about 0.88. It ranked as
well in Budapest (0.89) and worse in Long Beach
(0.73), and gave Swiss patients an average risk
of 70% where 93% had the
disease.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
Ranking and calibration, measured
<!--slot-->

**The AUC by ranks.** Rank all \(n\) predicted risks from 1 to <span class="lc-nowrap">\(n\),</span> ties
sharing their ranks. With \(n_1\) sick and \(n_0\) healthy, and \(R_1\) the sum
of the ranks of the sick,

$$\text{AUC} = \frac{R_1 - n_1 (n_1 + 1)/2}{n_1 n_0}$$

It is the [rank sum test](/lectures/biostatistics/nonpar-meandiff/) divided by
the number of pairs. Counting the pairs one by one gives the same:

For a yes or no outcome the AUC is also called the **c-statistic**.

**Calibration** has levels.[^6] Let \(\hat\eta\) be the formula's
log-odds for a patient. In the new hospital we fit

$$\log \frac{p}{1-p} = a + b \, \hat\eta$$

The **slope** is <span class="lc-nowrap">\(b\).</span> **Calibration in the large** asks whether the average
risk is right: fix <span class="lc-nowrap">\(b = 1\),</span> by entering \(\hat\eta\) as an *offset*, and fit
\(a\) alone. It is 0 when the average is right.

The Swiss slope could be anything from
0.15 to 1.11 (95%
confidence interval). Calibration needs many patients of **both** kinds, sick
and healthy.

**Case mix.** The AUC depends on how different the patients are from one
another, even when a formula is exactly right. **Simulate** two crowds in which
the formula is the truth, one with widely differing risks, one with similar
ones:

So a lower AUC elsewhere can come from a crowd that is more alike, from a
formula that fits worse there, or both.

{{% lectures/code %}}

``` r
d <- by$Budapest
gap <- outer(d$risk[d$sick], d$risk[!d$sick], "-")
c(ranks = auc(d$risk, d$sick),
  pairs = mean((gap > 0) + 0.5 * (gap == 0)))
```

        ranks     pairs 
    0.8872969 0.8872969 

``` r
in_large <- sapply(by, function(d) {
  m <- glm(sick ~ offset(lp), binomial, d)
  c(a = coef(m)[[1]], low = confint.default(m)[1],
    high = confint.default(m)[2])
})
round(in_large, 2)
```

         Cleveland (home) Budapest Switzerland Long Beach
    a                0.00    -0.35        2.43      -0.07
    low             -0.31    -0.68        1.63      -0.55
    high             0.31    -0.01        3.24       0.41

``` r
round(check[c("slope", "slope_low", "slope_high"), ], 2)
```

               Cleveland (home) Budapest Switzerland Long Beach
    slope                  1.00     0.93        0.63       0.56
    slope_low              0.78     0.73        0.15       0.27
    slope_high             1.22     1.14        1.11       0.85

``` r
set.seed(6)
mix <- function(spread) {
  lp <- rnorm(100000, 0, spread)
  auc(plogis(lp), runif(100000) < plogis(lp))
}
c(varied = mix(2), alike = mix(1))
```

       varied     alike 
    0.8612230 0.7399763 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
hospitals <- c("Cleveland (home)", "Budapest", "Switzerland",
               "Long Beach")
everyone <- rbind(cbind(hospital = "cleveland", home), away)
everyone$hospital <- factor(everyone$hospital,
  c("cleveland", "budapest", "switzerland", "longbeach"), hospitals)
have <- complete.cases(everyone[, all.vars(six)[-1]])
used <- everyone[have, ]
used$risk <- predict(fit, used, type = "response")
used$lp <- predict(fit, used) # the same, as log-odds
left_out <- table(everyone$hospital[!have])
table(used$hospital)
```

    Cleveland (home)         Budapest      Switzerland       Long Beach 
                 303              293              117              144 

``` r
left_out
```

    Cleveland (home)         Budapest      Switzerland       Long Beach 
                   0                1                6               56 

``` r
by <- split(used, used$hospital)
profile <- sapply(by, function(d) c(
  sick = mean(d$sick), age = mean(d$age), men = mean(d$sex),
  heart_rate = mean(d$thalach), st_below_zero = sum(d$oldpeak < 0)))
round(profile, 2)
```

                  Cleveland (home) Budapest Switzerland Long Beach
    sick                      0.46     0.36        0.93       0.79
    age                      54.44    47.83       55.38      59.37
    men                       0.68     0.73        0.91       0.97
    heart_rate              149.61   139.13      122.30     121.95
    st_below_zero             0.00     0.00       11.00       1.00

``` r
set.seed(5)
ranking <- sapply(by, function(d) {
  again <- replicate(2000, {
    i <- sample(nrow(d), replace = TRUE)
    auc(d$risk[i], d$sick[i])
  })
  c(auc = auc(d$risk, d$sick), quantile(again, c(0.025, 0.975)))
})
round(ranking, 3)
```

          Cleveland (home) Budapest Switzerland Long Beach
    auc              0.890    0.887       0.750      0.730
    2.5%             0.853    0.843       0.539      0.625
    97.5%            0.924    0.926       0.934      0.828

``` r
ranks <- data.frame(t(ranking), check.names = FALSE)
ranks$place <- factor(hospitals, rev(hospitals))
ggplot(ranks, aes(auc, place)) +
  geom_vline(xintercept = 0.5, linetype = "dashed") +
  geom_pointrange(aes(xmin = `2.5%`, xmax = `97.5%`),
                  linewidth = 0.9) +
  geom_text(aes(label = num(auc, 2)), vjust = -0.7) +
  scale_x_continuous(limits = c(0.45, 1),
                     breaks = c(0.5, 0.75, 1)) +
  labs(x = "AUC (0.5 is a coin toss)", y = NULL)
```

``` r
check <- sapply(by, function(d) {
  line <- glm(sick ~ lp, binomial, d)
  c(predicted = mean(d$risk), observed = mean(d$sick),
    slope = coef(line)[[2]],
    slope_low = confint.default(line)[2, 1],
    slope_high = confint.default(line)[2, 2])
})
round(check, 2)
```

               Cleveland (home) Budapest Switzerland Long Beach
    predicted              0.46     0.40        0.70       0.80
    observed               0.46     0.36        0.93       0.79
    slope                  1.00     0.93        0.63       0.56
    slope_low              0.78     0.73        0.15       0.27
    slope_high             1.22     1.14        1.11       0.85

``` r
groups <- do.call(rbind, lapply(by, function(d) {
  quarter <- cut(rank(d$risk, ties.method = "first"), 4)
  do.call(rbind, lapply(split(d, quarter), function(g) {
    ci <- binom.test(sum(g$sick), nrow(g))$conf.int
    data.frame(place = g$hospital[1], predicted = mean(g$risk),
               observed = mean(g$sick),
               low = ci[1], high = ci[2])
  }))
}))
percent <- function(x) paste0(100 * x, "%")
ggplot(groups, aes(predicted, observed)) +
  geom_abline(linetype = "dashed") +
  geom_pointrange(aes(ymin = low, ymax = high),
                  colour = "#0f7981") +
  facet_wrap(~place, ncol = 2) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) +
  scale_x_continuous(breaks = c(0.2, 0.5, 0.8), labels = percent) +
  scale_y_continuous(breaks = c(0, 0.5, 1), labels = percent) +
  labs(x = "Risk the formula gave", y = "Share with disease")
```

{{% lectures/then %}}
Ranking and calibration, measured
{{% /lectures/then %}}
{{% /lectures/code %}}

## Other patients, other habits

The patients differ. At home 46% had the disease, in
Switzerland 93% and in Long Beach
79%, where 97 in 100 are men. A
formula carries its starting level from home.

So may habits of measuring. The highest heart rate averages
150 beats a minute at home and
122 in Switzerland, for reasons our files cannot
give. And 11 Swiss patients have an ST depression
below zero, a value that never occurs at home.

In Long Beach 56 patients could not be scored because
of blanks. We cannot say how much each explains.

## Repair before you rebuild

**Recalibration** keeps the weights and refits one or two
numbers on local patients. The first is the intercept, an amount added to every
patient's [log-odds](/lectures/biostatistics/glm/). The second, if needed, is the
slope, which stretches or squeezes them.

{{% lectures/walkthrough id="2" %}}
What becomes of a 50% risk in Switzerland?
<!--slot-->

1.  The formula says 50%. That is odds of 1, or log-odds of 0.

2.  To match the average risk with what happened, every Swiss log-odds needs
    this much added:

    2.43

3.  Back to odds, with the calculator key *eˣ*.

    \(e^{2.43} = 11.4\)

4.  And to a risk, which is odds divided by odds plus one.

    11.4 / 12.4 =
    0.92

{{% lectures/result %}}

In Switzerland the formula's 50% should read about 92%.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
swiss <- by$Switzerland
shift <- glm(sick ~ offset(lp), binomial, swiss)
up <- coef(shift)[[1]]
c(add = up, odds = exp(up), risk = plogis(up))
```

           add       odds       risk 
     2.4317917 11.3792522  0.9192197 

``` r
mean(plogis(swiss$lp + up)) # the new average risk
```

    [1] 0.9316239

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Every Swiss risk goes up and nobody changes places, so the AUC stays. With
8 healthy patients there is too little to learn a Swiss slope
from. In Long Beach we try both.

A predicted 30% becomes about 49%, and a predicted 90% about
84%. Such repairs fit the patients used to make them, so they too must
be tested on the next ones. Until then nobody in Switzerland or Long Beach should
read the home formula's percentages to a patient.

{{% lectures/deeper %}}
How far to go with a repair, and whether it helps a decision
<!--slot-->

**Updating**, from least to most: refit the intercept only; intercept and slope;
all weights again; add new columns. Each step needs more local patients than the
one before. Refitting everything throws away what the home patients taught.

**Does using it help?** A score of ranking or calibration does not say. **Net
benefit** counts true alarms and subtracts false ones, each false one at the
exchange rate set by the
[threshold](/lectures/artificial-intelligence/evaluation/) <span class="lc-nowrap">\(t\),</span> the risk at
which one would act:

$$\text{NB} = \frac{TP}{n} - \frac{FP}{n} \cdot \frac{t}{1-t}$$

A **decision curve** draws it over a range of thresholds, next to acting on
everybody and on nobody (which scores 0).

**What to publish.** Others can only test and repair a formula that is reported in
full, with every weight and the intercept, who was studied, how each column was
measured and what was missing. The TRIPOD+AI checklist sets this out.[^7]

At a threshold of 30%, the unrepaired formula clearly beats acting on everybody
in Cleveland and Budapest. In Long Beach it does no better than treating every
patient as a likely case, and in Switzerland it does worse.

{{% lectures/code %}}

``` r
benefit <- function(d, t = 0.3) {
  act <- d$risk >= t
  odds <- t / (1 - t)
  c(formula = mean(act & d$sick) - mean(act & !d$sick) * odds,
    everybody = mean(d$sick) - mean(!d$sick) * odds)
}
round(sapply(by, benefit), 3)
```

              Cleveland (home) Budapest Switzerland Long Beach
    formula              0.332    0.243       0.828      0.693
    everybody            0.227    0.088       0.902      0.702

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
beach <- glm(sick ~ lp, binomial, by$`Long Beach`)
round(coef(beach), 2)
```

    (Intercept)          lp 
           0.44        0.56 

``` r
new <- function(risk) plogis(predict(beach,
  data.frame(lp = qlogis(risk))))
round(new(c(0.3, 0.9)), 2)
```

       1    2 
    0.49 0.84 

{{% lectures/then %}}
How far to go with a repair, and whether it helps a decision
{{% /lectures/then %}}
{{% /lectures/code %}}

## A note in three envelopes

The doctor writes one note for all three.

> Our formula uses six things from a history and an exercise test. On the
> patients who built it, with the flattery taken off, its AUC is about
> 0.88. Budapest may use it. It ranked patients there
> about as well as at home, and its risks came out close to what was found.
> Switzerland and Long Beach must adjust it on their own patients and test it
> again before anybody reads one of its percentages to a patient.

"It worked in one place and stumbled in two," says the doctor.

"And you know that," says the statistician, "because you looked."

The doctor has the third envelope still open. "Before this goes," the doctor
says, "what was in the Swiss file? You said something about cholesterol."

You did. It reads 0 for all
123 Swiss
patients.

[^1]: Shmueli, G. (2010). To explain or to predict? *Statistical Science*,
    25(3), 289-310. Explanation and prediction are different goals, and a model
    good at one need not be good at the other.
    <https://doi.org/10.1214/10-STS330>

[^2]: Heinze, G., Wallisch, C., & Dunkler, D. (2018). Variable selection: a
    review and recommendations for the practicing statistician. *Biometrical
    Journal*, 60(3), 431-449. <https://doi.org/10.1002/bimj.201700067>

[^3]: Steyerberg, E. W., Harrell, F. E., Borsboom, G. J., and others
    (2001). Internal validation of predictive models. *Journal of Clinical
    Epidemiology*, 54(8), 774-781. They recommend the bootstrap, and find that
    holding some patients back wastes them.
    <https://doi.org/10.1016/S0895-4356(01)00341-9>

[^4]: Riley, R. D., Snell, K. I. E., Ensor, J., and others (2019). Minimum
    sample size for developing a multivariable prediction model: part II, binary
    and time-to-event outcomes. *Statistics in Medicine*, 38(7), 1276-1296.
    <https://doi.org/10.1002/sim.7992>

[^5]: Detrano, R., Janosi, A., Steinbrunn, W., and others (1989).
    International application of a new probability algorithm for the diagnosis
    of coronary artery disease. *The American Journal of Cardiology*, 64(5),
    304-310. Their patient numbers differ somewhat from ours. Their formula
    overpredicted disease in Budapest and Long Beach and underpredicted it in
    Switzerland. <https://doi.org/10.1016/0002-9149(89)90524-9>

[^6]: Van Calster, B., Nieboer, D., Vergouwe, Y., and others (2016). A
    calibration hierarchy for risk models was defined: from utopia to empirical
    data. *Journal of Clinical Epidemiology*, 74, 167-176.
    <https://doi.org/10.1016/j.jclinepi.2015.12.005>

[^7]: Collins, G. S., Moons, K. G. M., Dhiman, P., and others (2024).
    TRIPOD+AI statement. *BMJ*, 385, e078378.
    <https://doi.org/10.1136/bmj-2023-078378> On the testing itself, see Collins,
    G. S., and others (2024), *BMJ*, 384, e074819,
    <https://doi.org/10.1136/bmj-2023-074819>
