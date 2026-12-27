---
title: Predicting Yes or No
description: >-
  The doctor wants to know whether this patient has the disease. A straight line
  answers with a risk of 118%, so we need a curve that respects the limits of a
  probability, and then the wider family of models it belongs to.
date: 2020-12-10T00:00:00.000Z
weight: 90
tags:
  - r
  - regression
  - hypothesis
math: true
aliases:
  - /lectures/biostat-ukrida/12-glm/
  - /lectures/biostat-ukrida/12-glm/slide/
  - /note/biostat-ukrida/12-glm/
  - /note/biostat-ukrida/12-glm/slide/
params:
  kind: lecture
---


The doctor has been patient through all your averages and groups. Now a finger
lands on one record.

"I do not treat a group," the doctor says. "I treat whoever is sitting in front
of me. Do they have the disease? Yes or no?"

We have a tool that looks ready. The
[line](/lectures/biostatistics/cor/) through age and heart rate took one number
and returned another. Why not put disease on the vertical axis?

## A line walks through the wall

We open the folder, its
[backwards label](/lectures/biostatistics/independence/) repaired, and write
disease as a number: 1 for sick, 0 for well. Our first clue is the highest
heart rate each patient reached in an exercise test.

Then we draw the straight line that runs closest to these zeros and ones. Its
height should be the **risk**: the chance that a patient has the disease.

The line falls: patients who reach higher rates are less often sick. That is
sensible, but its ends are not. A man of
67 who reached only
71 beats per minute gets a risk of
118%. The patient at 202 beats gets less
than zero.

<figure id="fig-line">
<img src="figures/fig-line-1.svg" alt="Two bands of dots, at 0% and at 100%, spread along heart rate from about 70 to 200 beats per minute. A straight line falls from 118% on the left to just below 0% on the right." loading="lazy">
<figcaption>Figure 1: Each dot is a patient, sick at the top, well at the bottom. The line breaks through both walls.</figcaption>
</figure>

A risk has two walls, at 0% and at 100%. A line has never heard of them.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
# the label is reversed, see chapter 5
heart$disease <- heart$target == 0
heart$disease <- as.numeric(heart$disease) # 1 sick, 0 well
```

``` r
line <- lm(disease ~ thalach, data = heart)
coef(line)
```

     (Intercept)      thalach 
     1.829920263 -0.009184788 

``` r
range(fitted(line)) # lowest and highest predicted risk
```

    [1] -0.0254069  1.1778003

``` r
library(ggplot2)
set.seed(1) # scatter the dots the same way every time
ggplot(heart, aes(thalach, disease)) +
  geom_hline(yintercept = c(0, 1), linetype = "dotted") +
  geom_jitter(width = 0, height = 0.03, alpha = 0.4) +
  geom_line(aes(y = fitted(line)), linewidth = 1) +
  annotate("text", x = min(heart$thalach) + 5,
           y = max(fitted(line)), hjust = 0,
           label = paste0(round(100 * max(fitted(line))), "%")) +
  scale_y_continuous(breaks = c(0, 0.5, 1),
                     labels = c("0%", "50%", "100%")) +
  labs(x = "Highest heart rate (beats per minute)",
       y = "Risk of disease")
```

{{% /lectures/code %}}

## A scale without walls

Cutting the line off at the walls would claim certainty for some patients. Better
to remove the walls.

The first change is familiar to gamblers. **Odds** are the chance that something
happens divided by the chance that it does not. A risk of 75% is odds of 3, "three
to one": three sick patients for every well one. Odds have a floor at 0 but no
ceiling.

The second change removes the floor. The **logarithm** turns "times" into "plus":
each time the odds are multiplied by the same number, their logarithm goes up by
the same step. The result is the **log-odds**, or **logit**.

{{% lectures/table %}}
<div class="table-scroll">

| Risk | Odds | Log-odds |
|-----:|-----:|---------:|
|   1% | 0.01 |     -4.6 |
|  10% | 0.11 |     -2.2 |
|  25% | 0.33 |     -1.1 |
|  50% |    1 |      0.0 |
|  75% |    3 |      1.1 |
|  90% |    9 |      2.2 |
|  99% |   99 |      4.6 |

</div>
<!--slot-->
One half sits in the middle, at log-odds 0.
{{% /lectures/table %}}

Log-odds run without end in both directions, so a straight line is welcome
there.

{{% lectures/code %}}

``` r
p <- c(0.01, 0.10, 0.25, 0.50, 0.75, 0.90, 0.99)
data.frame(p, odds = round(p / (1 - p), 2),
           log_odds = round(log(p / (1 - p)), 2))
```

         p  odds log_odds
    1 0.01  0.01     -4.6
    2 0.10  0.11     -2.2
    3 0.25  0.33     -1.1
    4 0.50  1.00      0.0
    5 0.75  3.00      1.1
    6 0.90  9.00      2.2
    7 0.99 99.00      4.6

{{% /lectures/code %}}

## Bend the line

So we draw a straight line for the **log-odds** of disease, and then translate it
back into risk. On the way back it bends into an S, the **logistic curve**, which
creeps towards the walls and never touches them. This is **logistic regression**.

{{% lectures/walkthrough id="1" %}}
What risk does the curve give a patient who reached 150 beats?
<!--slot-->

1.  At zero beats the log-odds are 6.39, and they drop by
    0.044 for every beat.

    6.39 − 0.04395 × 150 = -0.20

2.  Undo the logarithm, with the calculator key marked *eˣ*. That gives the odds.

    \(e^{-0.20} = 0.82\)

3.  For a risk, divide the odds by the odds plus one.

    0.82 / 1.82 = 0.45

{{% lectures/result %}}

A patient who reached 150 beats has a predicted risk of 45%.

{{% /lectures/result %}}
{{% lectures/formula %}}

On the log-odds scale the model is a straight line:

$$\log \frac{p}{1-p} = \beta_0 + \beta_1 x$$

Solved for the risk <span class="lc-nowrap">\(p\),</span> it is the logistic curve:

$$p = \frac{1}{1 + e^{-(\beta_0 + \beta_1 x)}}$$

\(x\) is the heart rate, \(\beta_0\) the start and \(\beta_1\) the change for
each beat.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
logistic <- glm(disease ~ thalach, family = binomial,
                data = heart)
coef(logistic)
```

    (Intercept)     thalach 
     6.39145193 -0.04395129 

``` r
# Predicted risk at three heart rates
predict(logistic, data.frame(thalach = c(71, 150, 202)),
        type = "response")
```

             1          2          3 
    0.96341728 0.44985889 0.07679529 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The two patients who broke the line now get
96%
and
8%,
both possible.

<figure id="fig-curve">
<img src="figures/fig-curve-1.svg" alt="Risk of disease against highest heart rate. A solid S-shaped curve falls from above 90% to below 10% inside a shaded band. A dashed straight line runs near it in the middle and leaves the range from 0% to 100% at the ends." loading="lazy">
<figcaption>Figure 2: The logistic curve, the range of plausible curves (shaded, 95%) and the straight line (dashed).</figcaption>
</figure>

In <a href="#fig-curve" class="quarto-xref">Figure 2</a>, line and curve part mainly at the ends, where the sickest and
healthiest looking patients are.

{{% lectures/deeper %}}
How the curve is chosen
<!--slot-->

A straight line is usually fitted by **least squares**, which makes the squared
distances to the points as small as possible. That method takes for granted that
the scatter around the line is the same everywhere. It cannot be here: an outcome
that is 0 or 1 with probability \(p\) has variance <span class="lc-nowrap">\(p(1-p)\),</span> which changes as
\(p\) does.

So the logistic curve is fitted by [**maximum likelihood**](/lectures/statistics/likelihood/) instead. Of all such
curves, the computer picks the one under which the yes and no answers that we
actually saw were most probable. In R the function is `glm()`, for *generalised
linear model*, and `family = binomial` says that the outcome is a yes or a no.

The slope \(\beta_1\) is a *difference* in log-odds. Undo the logarithm, and a
difference of logarithms becomes a *ratio*, <span class="lc-nowrap">\(e^{\beta_1}\).</span> The interval around
it is found on the log-odds scale and translated back in the same way.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
grid <- data.frame(thalach = 70:205)
on_logit <- predict(logistic, grid, se.fit = TRUE)
grid$risk <- plogis(on_logit$fit) # plogis undoes the logit
grid$low <- plogis(on_logit$fit - 1.96 * on_logit$se.fit)
grid$high <- plogis(on_logit$fit + 1.96 * on_logit$se.fit)
ggplot(grid, aes(thalach, risk)) +
  geom_ribbon(aes(ymin = low, ymax = high),
              fill = "#0f7981", alpha = 0.2) +
  geom_line(linewidth = 1, colour = "#0f7981") +
  geom_line(aes(y = predict(line, grid)),
            linetype = "dashed", colour = "#8a4b00") +
  annotate("text", x = 82, y = 1.14, hjust = 0,
           label = "straight line", colour = "#8a4b00") +
  annotate("text", x = 70, y = 0.76, hjust = 0,
           label = "logistic curve", colour = "#0f7981") +
  scale_y_continuous(breaks = seq(0, 1, 0.25),
                     labels = paste0(seq(0, 100, 25), "%")) +
  labs(x = "Highest heart rate (beats per minute)",
       y = "Risk of disease")
```

{{% /lectures/code %}}

## Ten beats at a time

The slope is a change in log-odds, a unit in which nobody has ever thought.
Translated back, it becomes an **odds ratio**: the number that multiplies the
odds when heart rate goes up.

One beat multiplies the odds by 0.957, which sounds
like nothing. So we count in tens.

{{% lectures/keynumber %}}
0.64
<!--slot-->

is what the odds of disease are multiplied by for every ten beats more:
about a third lower. Plausible values run from 0.56 to
0.73 (a 95% confidence interval).

{{% /lectures/keynumber %}}

The interval does not reach 1, which would mean heart rate tells us nothing. Like interest on
savings, the factor compounds: twenty beats multiply the odds by
0.42. All this takes for granted that patients do not
influence each other and that the log-odds follow a straight line.

{{% lectures/code %}}

``` r
slope <- coef(logistic)[["thalach"]]
exp(slope)      # odds ratio for one beat more
```

    [1] 0.9570006

``` r
exp(10 * slope) # odds ratio for ten beats more
```

    [1] 0.6443502

``` r
ci <- confint(logistic)["thalach", ]
round(exp(10 * ci), 2)
```

     2.5 % 97.5 % 
      0.56   0.73 

{{% /lectures/code %}}

## Odds are not risk

The tempting sentence is "ten more beats, a third less *risk*". It is wrong. A
yes or no clue shows how wrong: did exercise bring on chest pain?

{{% lectures/walkthrough id="2" %}}
How much more often are patients with that chest pain sick?
<!--slot-->

1.  The risk is the share who are sick: 76 of
    99 with the pain, 62 of
    204 without.

    77% and 30%

2.  Divide one risk by the other. This is the **risk ratio**.

    0.768 / 0.304 = 2.5

3.  The odds are the sick for every well one.

    76 / 23 = 3.30

    62 / 142 = 0.437

4.  Divide them: the odds ratio.

    3.30 / 0.437 = 7.6

{{% lectures/result %}}

With the pain: 2.5 times the risk, but
7.6 times the odds.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
pain <- table(angina = heart$exang, disease = heart$disease)
pain
```

          disease
    angina   0   1
         0 142  62
         1  23  76

``` r
share <- pain[, "1"] / rowSums(pain) # risk of disease
odds <- share / (1 - share)
c(risk_ratio = share[["1"]] / share[["0"]],
  odds_ratio = odds[["1"]] / odds[["0"]])
```

    risk_ratio odds_ratio 
      2.525904   7.568022 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Both are correct, and they answer different questions. Read the odds ratio as a
risk ratio and you roughly triple the story. The two come close when the disease
is rare in both groups, and here nearly half are sick.

On the curve too, every ten beats multiply the odds alike, but not the risk.
From 110 to 120 beats the risk shrinks by 9%,
from 180 to 190 by 31%.

{{% lectures/takeaway %}}

An odds ratio does not say "this many times as likely".

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
at <- data.frame(thalach = c(110, 120, 180, 190))
risk <- predict(logistic, at, type = "response")
unname(risk[c(2, 4)] / risk[c(1, 3)]) # 120 vs 110, 190 vs 180
```

    [1] 0.9123278 0.6882885

{{% /lectures/code %}}

## More than one clue

The doctor does not decide from heart rate alone. We give the model four clues,
added up on the log-odds scale: age, sex, highest heart rate and exercise chest
pain.

Each odds ratio now compares patients who **differ in that one respect and
match in the others**. It is an **adjusted** odds ratio.

<figure id="fig-forest">
<img src="figures/fig-forest-1.svg" alt="Four horizontal intervals with their values. Chest pain in exercise, 5.1 (2.7 to 9.7), and being a man, 4.5 (2.4 to 8.7), lie far above 1. Ten years of age, 1.49 (1.06 to 2.12), lies a little above 1. Ten beats of highest heart rate, 0.73 (0.63 to 0.85), lie below 1." loading="lazy">
<figcaption>Figure 3: Adjusted odds ratios with 95% confidence intervals. The dashed line marks no difference.</figcaption>
</figure>

At the same age, heart rate and chest pain, men have
4.5 times the odds of disease that women have. The odds
ratio of chest pain drops from
7.6 on its own to
5.1, and that of ten beats moves from
0.64 to 0.73. Part of what those
two seemed to say was said by the other clues.

{{% lectures/code %}}

``` r
full <- glm(disease ~ age + sex + thalach + exang,
            family = binomial, data = heart)
signif(coef(summary(full)), 3)
```

                Estimate Std. Error z value Pr(>|z|)
    (Intercept)   0.7420    1.77000   0.419 6.75e-01
    age           0.0397    0.01770   2.250 2.47e-02
    sex           1.5100    0.32500   4.640 3.45e-06
    thalach      -0.0311    0.00758  -4.110 3.98e-05
    exang         1.6300    0.32100   5.070 3.97e-07

``` r
units <- c(age = 10, sex = 1, thalach = 10, exang = 1)
logs <- cbind(or = coef(full), confint(full))[names(units), ]
ratios <- exp(logs * units)
round(ratios, 2)
```

              or 2.5 % 97.5 %
    age     1.49  1.06   2.12
    sex     4.52  2.43   8.72
    thalach 0.73  0.63   0.85
    exang   5.09  2.74   9.70

``` r
table4 <- data.frame(ratios, check.names = FALSE)
table4$term <- c("10 years older", "Man, not woman",
                 "10 more beats", "Exercise chest pain")
digit <- ifelse(table4$or < 2, "%.2f", "%.1f")
table4$term <- paste0(table4$term, "\n", sprintf(
  paste0(digit, " (", digit, " to ", digit, ")"),
  table4$or, table4$`2.5 %`, table4$`97.5 %`))
table4$term <- factor(table4$term,
                      levels = table4$term[c(1, 3, 2, 4)])
ggplot(table4, aes(or, term)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_pointrange(aes(xmin = `2.5 %`, xmax = `97.5 %`),
                  colour = "#0f7981", linewidth = 1) +
  scale_x_log10(breaks = c(0.5, 1, 2, 4, 8)) +
  expand_limits(x = 0.5) +
  labs(x = "Odds ratio (1 = no difference)", y = NULL)
```

{{% /lectures/code %}}

## Adjusted is not proven

"So a faster heart protects," says the doctor. It is worth being slow here.

Adjusting removes only what we measured, and only in the way we put it in the
model. Heart medicines such as beta blockers
keep the heart rate down, and the folder does not say who takes them. The arrow
may also point the other way: a sick heart, or its pain, may be why the test
stops early. And everyone here came in with a suspected heart problem, so these
numbers describe such patients, not people in the street.

{{% lectures/takeaway %}}

The model says which patients are more often sick, not what would happen if we
changed one of their numbers.

{{% /lectures/takeaway %}}

## From a risk to a yes or no

The doctor asked for yes or no, and we have a risk. So we need a **threshold**: the
risk at which we start to say yes. It works like the sensitivity of a smoke
alarm. Too keen, and it shrieks at toast; too dull, and it sleeps through a fire.

{{% lectures/table %}}
<div class="table-scroll">

| Say yes from | Sick, told no | Well, told yes | Right |
|-------------:|--------------:|---------------:|------:|
|          50% |            47 |             30 |   75% |
|          20% |             9 |             95 |   66% |

</div>
<!--slot-->
Of 138 sick and 165 well patients, who gets the wrong answer?
{{% /lectures/table %}}
<figure id="fig-risks">
<img src="figures/fig-risks-1.svg" alt="Two histograms of predicted risk, one above the other. Patients without disease pile up at low risk and patients with disease at high risk, but the two overlap widely. Vertical lines at 20% and 50% cut through both." loading="lazy">
<figcaption>Figure 4: Predicted risk without and with disease. Thresholds: 50% solid, 20% dashed.</figcaption>
</figure>

The groups in <a href="#fig-risks" class="quarto-xref">Figure 4</a> overlap, so moving the threshold only trades one mistake
for the other. The choice is a decision about **which mistake is worse**. Choosing
20% says that a missed case is as bad as four false alarms. That is for the doctor
and the patient to decide, and a "yes" from a model is no diagnosis.

We also judged the model on the patients it was fitted to, which
**flatters** it. A fair test needs
[patients it has never seen](/lectures/artificial-intelligence/evaluation/).

{{% lectures/code %}}

``` r
heart$risk <- predict(full, type = "response")
verdict <- function(cut) {
  table(disease = heart$disease, say_yes = heart$risk >= cut)
}
verdict(0.5)
```

           say_yes
    disease FALSE TRUE
          0   135   30
          1    47   91

``` r
verdict(0.2)
```

           say_yes
    disease FALSE TRUE
          0    70   95
          1     9  129

``` r
heart$truth <- factor(heart$disease,
                      labels = c("No disease", "Disease"))
ggplot(heart, aes(risk, fill = truth)) +
  geom_histogram(breaks = seq(0, 1, 0.05), show.legend = FALSE) +
  geom_vline(xintercept = 0.5) +
  geom_vline(xintercept = 0.2, linetype = "dashed") +
  scale_fill_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(breaks = seq(0, 1, 0.25),
                     labels = paste0(seq(0, 100, 25), "%")) +
  facet_wrap(~truth, ncol = 1) +
  labs(x = "Predicted risk", y = "Patients")
```

{{% /lectures/code %}}

## Does the model fit?

First, are the risks honest? A forecaster's "20% rain" should come true one day in
five, and a "20% risk" in one patient in five. This is **calibration**. We check
it in five groups, from the lowest predicted risk to the highest.

<figure id="fig-calib">
<img src="figures/fig-calib-1.svg" alt="Five points climbing along a dashed diagonal from about 10% to about 90%. All lie close to the diagonal." loading="lazy">
<figcaption>Figure 5: Five groups of patients. On the dashed line, prediction and reality agree.</figcaption>
</figure>

The points stay close to the dashed line, on patients the model learnt from.

Second, do the extra clues help? If age, sex and chest pain added nothing to
heart rate, a gain in fit this large would almost never happen (p \< 0.001).

Third, does heart rate count the same at every age? When we
let age change what a heart rate is worth, called an
[interaction](/lectures/biostatistics/par-meandiff/), the odds ratio for ten
beats is about 0.56 at age 45 and 0.90 at 65. If age
changed nothing, a sign this strong would turn up about
4 times in 1,000 (p = 0.004).

We went looking, though: of six pairs of clues, this one gives the
smallest p-value. It is a lead to test on new patients, not yet a finding. Still,
our single odds ratio for heart rate may average quite different things.

{{% lectures/deeper %}}
Deviance, AIC and the shape of the model
<!--slot-->

The **deviance** measures how surprised a model is by the outcomes it saw: for
yes or no data it is minus twice the logarithm of their likelihood, so smaller is
better. Adding predictors never raises it. **AIC** adds a penalty of 2 for every
coefficient, so that a predictor must earn its place. It compares models fitted to
the same patients, and alone it means little.

<div class="table-scroll">

| Predictors | Deviance |   AIC |
|:-----------|---------:|------:|
| None       |    417.6 | 419.6 |
| Heart rate |    359.3 | 363.3 |
| Four clues |    302.3 | 312.3 |

</div>

The four predictors beat heart rate alone on both. The drop in deviance is
56.9 for three more coefficients, far
more than chance would give. This test needs nested models, one inside the other,
and a large sample.

The model also assumes a straight line in age and in heart rate on the log-odds
scale. Adding a curve for each gives no clear sign of a bend
(p = 0.36). The
interaction of age and heart rate gives an odds ratio for ten beats of
0.56, 0.71 and 0.90 at ages 45, 55 and
65.

One record appears twice in the folder. Dropping the copy changes no conclusion
here.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
band <- cut(heart$risk, quantile(heart$risk, 0:5 / 5),
            include.lowest = TRUE)
groups <- data.frame(predicted = tapply(heart$risk, band, mean),
                     observed = tapply(heart$disease, band, mean),
                     n = as.vector(table(band)))
round(groups, 2)
```

                   predicted observed  n
    [0.0201,0.161]      0.10     0.11 61
    (0.161,0.32]        0.24     0.18 60
    (0.32,0.496]        0.41     0.48 61
    (0.496,0.806]       0.63     0.63 60
    (0.806,0.969]       0.90     0.87 61

``` r
ggplot(groups, aes(predicted, observed)) +
  geom_abline(linetype = "dashed") +
  geom_point(size = 3) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  scale_x_continuous(breaks = seq(0, 1, 0.25),
                     labels = paste0(seq(0, 100, 25), "%")) +
  scale_y_continuous(breaks = seq(0, 1, 0.25),
                     labels = paste0(seq(0, 100, 25), "%")) +
  labs(x = "Risk the model gave", y = "Share who were sick")
```

``` r
none <- glm(disease ~ 1, family = binomial, data = heart)
data.frame(model = c("none", "heart rate", "four predictors"),
           deviance = round(c(deviance(none), deviance(logistic),
                              deviance(full)), 1),
           AIC = round(c(AIC(none), AIC(logistic), AIC(full)), 1))
```

                model deviance   AIC
    1            none    417.6 419.6
    2      heart rate    359.3 363.3
    3 four predictors    302.3 312.3

``` r
anova(logistic, full, test = "Chisq")
```

    Analysis of Deviance Table

    Model 1: disease ~ thalach
    Model 2: disease ~ age + sex + thalach + exang
      Resid. Df Resid. Dev Df Deviance Pr(>Chi)    
    1       301     359.26                         
    2       298     302.34  3   56.915 2.68e-12 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
bent <- update(full, . ~ . + I(age^2) + I(thalach^2))
anova(full, bent, test = "Chisq")$`Pr(>Chi)`[2]
```

    [1] 0.3633911

``` r
mixed <- update(full, . ~ . + age:thalach)
anova(full, mixed, test = "Chisq")$`Pr(>Chi)`[2]
```

    [1] 0.004335762

``` r
b <- coef(mixed)
# Odds ratio for ten beats at ages 45, 55 and 65
ages <- c(45, 55, 65)
unname(exp(10 * (b["thalach"] + ages * b["age:thalach"])))
```

    [1] 0.5613470 0.7112451 0.9011709

{{% /lectures/code %}}

## Some answers are counts

The doctor has one more folder. It follows 60 of the patients through a year with
an exercise programme, and it is **simulated**: these visits never happened. Each
patient was offered 1, 2 or 3 sessions a week, and we count unplanned clinic
visits. Everybody was offered some, so we can compare more sessions with fewer, not with
none.

A count has a floor at zero, unknown to a straight line, and no ceiling, unlike
the S. So the line now follows the *logarithm* of the count we expect, and the
scatter around it is described by the **Poisson distribution**.

Translated back, the number for sessions is now a **rate ratio**, which
multiplies that count. At the average age the model expects 1.9
visits with one session a week, 1.5 with two and
1.2 with three. Each step multiplies by
0.78, with a 95% confidence interval from
0.60 to 1.02.

<figure id="fig-visits">
<img src="figures/fig-visits-1.svg" alt="Dots of yearly visits, from 0 to 4, above 1, 2 and 3 weekly sessions. A gently falling curve runs from just under 2 visits to just over 1. The dots scatter widely around it." loading="lazy">
<figcaption>Figure 6: SIMULATED follow-up of 60 patients. The curve shows the visits expected at the average age.</figcaption>
</figure>

That interval just includes 1. We fail to reject "sessions make no difference".
We have **not** shown that they make none: the data are compatible with anything
from 40% fewer visits per session to slightly more.

Being simulated, this folder lets us peek. The
[script that made it](/lectures/data/followup.R) used a true rate ratio of
0.70. The effect was there all along, and 60 patients were too few
to pin it down. Real folders are not so obliging.

Poisson also assumes that the counts do not scatter too widely. Ours pass.

{{% lectures/deeper %}}
The Poisson formula, and is the scatter believable?
<!--slot-->

The Poisson distribution describes counts of events in a fixed time, here a year,
when they happen independently and at a steady rate. It has one number: the
expected count <span class="lc-nowrap">\(\lambda\).</span> It must be positive, so its logarithm follows the
line:

$$\begin{aligned} \log \lambda &= \beta_0 + \beta_1 \times \text{sessions} \\ &\quad + \beta_2 \times \text{age} \end{aligned}$$

The distribution has its variance equal to its mean. Real counts often spread
more than that, for instance when a few patients return again and again. This is
[**overdispersion**](/lectures/statistics/counts/), and it makes the intervals too narrow. To check, we square the
distances between counts and fitted values, scale each by the variance Poisson
expects, and divide the sum by the degrees of freedom: the number of patients
minus the number of coefficients.

Near 1 is what Poisson expects, and well above 1 is trouble. Ours is
0.73, so there is no sign of extra spread. A method called
quasi-Poisson would use this number to shrink the interval until 1 falls just
outside it. Switching methods after seeing which side of 1 each one lands on is not
analysis, so we keep the model we started with.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
followup <- read.csv("../../data/followup.csv") # SIMULATED
table(followup$visits)
```

     0  1  2  3  4 
    11 21 16  9  3 

``` r
aggregate(visits ~ sessions, data = followup, FUN = mean)
```

      sessions visits
    1        1    2.0
    2        2    1.5
    3        3    1.1

``` r
counts <- glm(visits ~ sessions + age, family = poisson,
              data = followup)
rates <- exp(cbind(ratio = coef(counts), confint(counts)))
round(rates, 2)
```

                ratio 2.5 % 97.5 %
    (Intercept)  0.90  0.17   4.55
    sessions     0.78  0.60   1.02
    age          1.02  0.99   1.04

``` r
curve_at <- data.frame(sessions = seq(1, 3, 0.1),
                       age = mean(followup$age))
curve_at$visits <- predict(counts, curve_at, type = "response")
set.seed(1)
ggplot(followup, aes(sessions, visits)) +
  geom_jitter(width = 0.12, height = 0.12, alpha = 0.6) +
  geom_line(data = curve_at, linewidth = 1) +
  scale_x_continuous(breaks = 1:3) +
  labs(x = "Sessions offered a week", y = "Unplanned visits a year")
```

``` r
sum(residuals(counts, type = "pearson")^2) / df.residual(counts)
```

    [1] 0.7258595

{{% /lectures/code %}}

## One recipe, three dishes

<div class="table-scroll">

| Question   | Scatter    | Line for  | A clue gives  |
|:-----------|:-----------|:----------|:--------------|
| How much?  | bell curve | the mean  | a difference  |
| Yes or no? | coin toss  | log-odds  | an odds ratio |
| How many?  | Poisson    | log count | a rate ratio  |

</div>

Each model has a **distribution** for the scatter, a **linear predictor** that adds up
the weighted clues, and a **link**, the change of scale that joins the average
outcome to that sum. Together they are
the **generalised linear model**. The link changes the scale of the average, never
the data.

The ordinary line is the simplest of these models, with a link that does nothing.
Ask the general recipe for it and it returns our impossible line. It was a
generalised linear model all along, with the wrong distribution and link for the
job.

{{% lectures/deeper %}}
The family behind the recipe
<!--slot-->

This box is for the curious. The three distributions share one form, called the
**exponential family** (which is not the same as the exponential distribution):

$$\begin{aligned} f(y \mid \eta) = h(y) \exp \{ & \eta^\top T(y) \\ & - A(\eta) \} \end{aligned}$$

Here \(\eta\) is the **natural parameter**, \(T(y)\) is what the data contribute
to it, \(A(\eta)\) makes the probabilities add up to 1, and \(h(y)\) does not
involve the parameter.

**Bernoulli**, a single yes (<span class="lc-nowrap">\(y=1\))</span> or no (<span class="lc-nowrap">\(y=0\)):</span>

$$\begin{aligned} & p^y (1-p)^{1-y} \\ &= \exp \Big\{ y \log \frac{p}{1-p} \\ &\qquad\quad + \log(1-p) \Big\} \end{aligned}$$

so <span class="lc-nowrap">\(\eta = \log \frac{p}{1-p}\),</span> <span class="lc-nowrap">\(T(y) = y\),</span>
\(A(\eta) = \log(1 + e^\eta)\) and <span class="lc-nowrap">\(h(y) = 1\).</span> The logit was there from the
start.

**Poisson**:

$$\frac{\lambda^y e^{-\lambda}}{y!} = \frac{1}{y!} e^{y \log \lambda - \lambda}$$

so <span class="lc-nowrap">\(\eta = \log \lambda\),</span> <span class="lc-nowrap">\(T(y) = y\),</span> \(A(\eta) = e^\eta\) and
<span class="lc-nowrap">\(h(y) = 1/y!\).</span>

**Normal**, with both mean and variance as parameters:

$$\begin{aligned} & \frac{1}{\sqrt{2\pi\sigma^2}} e^{-\frac{(y-\mu)^2}{2\sigma^2}} \\ &= \frac{1}{\sqrt{2\pi}} \exp \Big\{ \frac{\mu}{\sigma^2} y - \frac{1}{2\sigma^2} y^2 \\ &\qquad - \frac{\mu^2}{2\sigma^2} - \log \sigma \Big\} \end{aligned}$$

so <span class="lc-nowrap">\(T(y) = (y, y^2)\),</span> <span class="lc-nowrap">\(h(y) = 1/\sqrt{2\pi}\),</span>

$$\eta = \left(\frac{\mu}{\sigma^2},\; -\frac{1}{2\sigma^2}\right)$$

and

$$\begin{aligned} A(\eta) &= \frac{\mu^2}{2\sigma^2} + \log\sigma \\ &= -\frac{\eta_1^2}{4\eta_2} - \frac{1}{2}\log(-2\eta_2) \end{aligned}$$

In each case the natural parameter is built from the link we used: the logit for
Bernoulli, the log for Poisson, and for the normal mean, with the variance taken
as fixed, the mean itself up to a constant factor. These are the **canonical
links**, and they are the defaults in `glm()`. The link of the bell curve, which
does nothing, is called the **identity**.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
coef(lm(disease ~ thalach, data = heart))
```

     (Intercept)      thalach 
     1.829920263 -0.009184788 

``` r
coef(glm(disease ~ thalach, family = gaussian, data = heart))
```

     (Intercept)      thalach 
     1.829920263 -0.009184788 

{{% /lectures/code %}}

## Would you publish it?

You now have an answer for the doctor. It is a risk, and with a threshold chosen
for stated reasons it becomes a yes or a no. Among these patients, men, older
patients, those with exercise chest pain and those with a lower highest heart rate
are more often sick.

"Splendid," says the doctor. "Write it up. I want to publish."

A folder from one clinic, decades old, with a label that was backwards, a model
tested on itself and an interaction we found by poking about. The doctor wants to
publish. [Would you believe this study?](/lectures/biostatistics/appraisal/)
