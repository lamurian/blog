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

We have a tool that looks ready for this. When we
[drew a line](/lectures/biostatistics/cor/) through age and heart rate, it
took one number and returned another. Why not put disease on the vertical axis?

## A line walks through the wall

We read the folder, [repair the label](/lectures/biostatistics/independence/),
and write disease as a number: 1 for sick, 0 for well.

Then we ask for the line that best predicts disease from `thalach`, the highest
heart rate reached in an exercise test. The fitted value should be the chance of
disease at that heart rate.

The slope is negative: patients who reach higher rates are less often sick. That
part is sensible. The range is not. One patient, a man of
67 who reached only
71 beats per minute, gets a risk of
118%. The patient who reached
202 beats gets a risk below zero.

<figure id="fig-line">
<img src="figures/fig-line-1.svg" alt="Two bands of dots, at 0 and at 1, spread along heart rate from about 70 to 200. A straight line falls from above 1 on the left to below 0 on the right." loading="lazy">
<figcaption>Figure 1: Each dot is a patient, at 1 if sick and at 0 if not (moved up or down a little, to be seen). The straight line leaves the range between the dotted walls at both ends.</figcaption>
</figure>

A probability has walls at 0 and 1. A line has never heard of them. It also
assumes that the scatter around it is the same everywhere, which cannot hold
here: when the outcome is 0 or 1 with probability <span class="lc-nowrap">\(p\),</span> its variance is
<span class="lc-nowrap">\(p(1-p)\),</span> so it changes as \(p\) does.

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
  labs(x = "Highest heart rate (beats per minute)", y = "Disease")
```

{{% /lectures/code %}}

## A scale without walls

We could cut the line off at 0 and 1, but then it would claim complete certainty
for some patients. A better idea is to change the scale until there are no walls
left.

First, turn the probability into **odds**: the chance that it happens divided by
the chance that it does not. A probability of 0.75 is odds of 3, three to one.
Odds have a floor at 0 and no ceiling. Then take the logarithm, giving the
**log-odds**, or **logit**, and the floor goes too.

A probability of one half is odds of 1 and log-odds of 0. Values the same
distance from one half get the same log-odds with opposite signs. The scale now
runs from minus infinity to plus infinity, and a straight line is welcome there.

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

So we let the *log-odds* of disease follow a straight line:

$$\log \frac{p}{1-p} = \beta_0 + \beta_1 x$$

Solve for \(p\) and the straight line turns into an S, the **logistic curve**,
which approaches 0 and 1 and never crosses them:

$$p = \frac{1}{1 + e^{-(\beta_0 + \beta_1 x)}}$$

This is **logistic regression**. In `R` it is `glm()`, for *generalised linear
model*, and `family = binomial` says that the outcome is a yes or a no. (The
name of the general idea will make sense before the end.)

The same two extreme patients now get
96%
and
8%.
High and low, and both possible.

We do not use least squares here. Instead `glm()` uses **maximum likelihood**: of
all such curves, it picks the one under which the yes and no answers we
actually saw were most probable.

<figure id="fig-curve">
<img src="figures/fig-curve-1.svg" alt="Risk of disease against highest heart rate. A solid S-shaped curve falls from above 0.9 to below 0.1 inside a shaded band. A dashed straight line runs near it in the middle and leaves the range from 0 to 1 at the ends." loading="lazy">
<figcaption>Figure 2: The logistic curve (solid) with its 95% confidence band, and the straight line (dashed).</figcaption>
</figure>

In the middle of <a href="#fig-curve" class="quarto-xref">Figure 2</a> the line and the curve nearly agree. They part at
the ends, which is where the sickest and healthiest looking patients are.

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
  labs(x = "Highest heart rate (beats per minute)",
       y = "Risk of disease")
```

{{% /lectures/code %}}

## Reading a coefficient

The slope is a change in log-odds, a unit in which nobody has ever thought.
Undo the logarithm with `exp()`. A *difference* of logarithms becomes a *ratio*,
so what we get is an **odds ratio**: the factor by which the odds are multiplied
when heart rate goes up.

One beat multiplies the odds by 0.957,
which sounds like nothing. But nobody compares patients one beat apart. For ten
beats the odds ratio is 0.64: the
odds of disease are about a third lower. The model is the same; only the unit
has become useful.

This estimate comes from one sample, so it needs a **confidence interval**.
`confint()` computes it on the log-odds scale, and we transform it with the
estimate.

The 95% interval runs from
0.56 to
0.73. It does not
include 1, the value meaning "no association". It relies on independent patients
and on a straight line on the log-odds scale. One record appears twice in the
folder; dropping the copy changes no conclusion here.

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

The tempting sentence is "patients who reached ten beats more have a third less
*risk*". It is wrong, and a yes or no predictor shows how wrong this kind of
slip can be. Take `exang`, chest pain brought on by exercise.

With chest pain, 77% are sick; without it,
30%. The risk is
2.5 times as high. The odds are
7.6
times as high. Both are correct, and they are different quantities. Read an odds
ratio as a risk ratio and you roughly triple the story.

The two come close when the disease is rare in both groups. In a folder
where almost half are sick, it is not. The curve shows the same thing: ten beats
always multiply the odds by one factor, but not the risk.

Going from 110 to 120 beats lowers the predicted risk by only a little, and
going from 180 to 190 lowers it by about 30%.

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

``` r
at <- data.frame(thalach = c(110, 120, 180, 190))
risk <- predict(logistic, at, type = "response")
unname(risk[c(2, 4)] / risk[c(1, 3)]) # 120 vs 110, 190 vs 180
```

    [1] 0.9123278 0.6882885

{{% /lectures/code %}}

## More than one clue

The doctor does not decide from heart rate alone. A logistic model takes several
predictors, added together on the log-odds scale, just as the line did.

Each coefficient now compares patients who **differ in that one respect and
match in the others**. These are **adjusted** odds ratios. We give age and heart
rate a unit of ten.

<figure id="fig-forest">
<img src="figures/fig-forest-1.svg" alt="Four horizontal intervals. Heart rate per 10 beats lies below 1. Age per 10 years lies a little above 1. Male sex and exercise chest pain lie far above 1 with wide intervals." loading="lazy">
<figcaption>Figure 3: Adjusted odds ratios with 95% confidence intervals, on a logarithmic scale. The dashed line marks no association.</figcaption>
</figure>

At the same age, heart rate and chest pain, men have
4.5 times the odds of disease that women have. Chest
pain in exercise multiplies the odds by 5.1, down
from the 7.6
we saw alone. Ten beats now give
0.73 instead of
0.64. Part of what heart
rate seemed to say was said by age, sex and chest pain too.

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
table4$term <- c("Age (+10 years)", "Male (vs female)",
                 "Heart rate (+10 beats)", "Exercise chest pain")
ggplot(table4, aes(or, term)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_pointrange(aes(xmin = `2.5 %`, xmax = `97.5 %`),
                  colour = "#0f7981") +
  scale_x_log10(breaks = c(0.5, 1, 2, 4, 8)) +
  labs(x = "Adjusted odds ratio", y = NULL)
```

{{% /lectures/code %}}

## Adjusted is not proven

"So a faster heart protects," says the doctor. It is worth being slow here.

Adjusting removes what we measured, in the way we put it in the model. It does
nothing about what the folder lacks. Some heart medicines, beta blockers for
one, keep the heart rate down, and the folder does not say who takes them. The
arrow may also point the other way: a sick heart, or the pain it causes, may be
why the test stops early. And everyone here came in with a suspected heart
problem, so these numbers describe such patients, not people in the street.

The model can say which patients are *more often* sick. It cannot say what would
happen if we changed one of their numbers.

## From a risk to a yes or no

The doctor asked for yes or no, and the model gives a risk between 0 and 1. To
get from one to the other we need a **threshold**: above it we say yes. The
obvious choice is one half.

At 0.5 we are right for 75% of the patients. We also send
47 sick people home with a "no". At 0.2 only 9 are
missed, but 95 healthy people are told "yes" instead of
30, and we are right for only 66%.

<figure id="fig-risks">
<img src="figures/fig-risks-1.svg" alt="Two histograms of predicted risk, one above the other. Healthy patients pile up at low risk and sick patients at high risk, but the two overlap widely. Vertical lines at 0.2 and 0.5 cut through both." loading="lazy">
<figcaption>Figure 4: Predicted risk for patients without and with disease. The solid line is a threshold of 0.5, the dashed line 0.2.</figcaption>
</figure>

The two groups in <a href="#fig-risks" class="quarto-xref">Figure 4</a> overlap, so no threshold separates them. Moving it
only trades one mistake for the other. A threshold is therefore a decision about
**which mistake is worse**. Choosing 0.2 amounts to saying that a missed case
costs as much as four false alarms. That is a question for the doctor and the
patient, and `R` has no opinion on it.

One warning before anyone quotes these tables. We judged the model on the very
patients it was fitted to. It was tuned to their quirks, so this **flatters**
it. A fair test needs patients the model has never seen, a theme of the
[second course](/lectures/artificial-intelligence/evaluation/).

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
  facet_wrap(~truth, ncol = 1) +
  labs(x = "Predicted risk", y = "Patients")
```

{{% /lectures/code %}}

## Does the model fit?

First, are the risks honest? Among patients told "20%", about one in five should
be sick. This is **calibration**. We sort the patients by predicted risk, cut
them into five groups, and compare what was predicted with what happened.

<figure id="fig-calib">
<img src="figures/fig-calib-1.svg" alt="Five points climbing along a dashed diagonal from about 0.1 to about 0.9. All lie close to the diagonal." loading="lazy">
<figcaption>Figure 5: Predicted and observed risk in five groups of patients. On the dashed line the two agree.</figcaption>
</figure>

The points stay close to the diagonal, but these are again the patients the model
learnt from.

Second, how much do the predictors explain? The **deviance** measures how
surprised a model is by the outcomes it saw: for yes or no data, it is minus
twice the log of their likelihood, so smaller is better. Adding predictors never raises it. **AIC**
adds a penalty of 2 for every coefficient, so that a predictor must earn its
place. It compares models fitted to the same patients, and alone means little.

The four predictors beat heart rate alone on both. The drop in deviance,
56.9 for three more coefficients, is
far larger than chance would give if the three added nothing
(<span class="lc-nowrap">\(p < 0.001\);</span> the test needs nested models and a large sample).

Third, is the model the right shape? It assumes a straight line in age and heart
rate on the log-odds scale, and it assumes that heart rate counts the same at
every age. We add curves, and then we let the effect of heart rate vary with age,
an [interaction](/lectures/biostatistics/par-meandiff/).

The curves give no clear sign of a bend. The second check is less kind, with
<span class="lc-nowrap">\(p = 0.004\).</span> The odds ratio for ten
beats is about 0.56 at age 45 and
0.90 at age 65, so heart rate seems to tell us much
less about older patients. We went looking, though: of the six pairs of
predictors, this one gives the smallest p-value. So it is a lead to test on new
patients and not yet a finding. But our
single adjusted odds ratio may be an average of quite different things.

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
  labs(x = "Predicted risk", y = "Share with disease")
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

The doctor has one more folder. It follows 60 of the patients through a year
with an exercise programme, and it is **simulated**: these visits never happened.
Each patient was offered 1, 2 or 3 sessions a week. We count the unplanned visits
to the clinic. Nobody was left out of the programme, so the folder can compare
more sessions with fewer, but not with none.

A count is 0, 1, 2 and so on. A straight line knows nothing of the floor at zero,
even if it happens to stay above it for these patients. A logistic curve has a
ceiling at 1, and counts have none. The usual starting point is the **Poisson
distribution**, which describes counts of events in a fixed time, here a year,
when they happen independently and at a steady rate. It has one number: the expected count <span class="lc-nowrap">\(\lambda\).</span> It must be positive, so we
let its *logarithm* follow the line:

$$\log \lambda = \beta_0 + \beta_1 \times \text{sessions} + \beta_2 \times \text{age}$$

After `exp()`, a coefficient is a **rate ratio**. At the same age, patients
offered one more session a week are expected to make
0.78 times as many visits, about
22% fewer. The 95% interval runs from
0.60 to
1.02.

<figure id="fig-visits">
<img src="figures/fig-visits-1.svg" alt="Dots of yearly visits, from 0 to 4, above 1, 2 and 3 weekly sessions. A gently falling curve runs from just under 2 visits to just over 1. The dots scatter widely around it." loading="lazy">
<figcaption>Figure 6: SIMULATED follow-up of 60 patients. Dots are patients, and the curve is the fitted number of visits at the average age.</figcaption>
</figure>

That interval includes 1, just. We fail to reject "sessions make no difference".
We have **not** shown that they make none: the data are compatible with anything
from 40% fewer visits per session to
slightly more. Because this folder is simulated, we can peek
behind it. The script that made it,
[`followup.R`](/lectures/data/followup.R),
used a true rate ratio of 0.70 per session. The effect was
there all along, and 60 patients were too few to pin it down. Real folders do
not let you peek.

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
  labs(x = "Sessions offered per week", y = "Unplanned visits")
```

{{% /lectures/code %}}

## Is the scatter believable?

The Poisson distribution has its variance equal to its mean. Real counts often
spread more than that, for instance when a few patients return again and again.
This is **overdispersion**, and it makes the intervals too narrow. To check, we
square the distances between counts and fitted values, scale each by the
variance Poisson expects, and divide the sum by the degrees of freedom.

Near 1 is what Poisson expects, and well above 1 is trouble. Ours is
0.73,
so there is no sign of extra spread. A method called quasi-Poisson would use this
number to shrink the interval until it just excludes 1. Switching methods after
seeing which side of 1 each one lands on is not analysis, so we keep the model we
started with.

{{% lectures/code %}}

``` r
sum(residuals(counts, type = "pearson")^2) / df.residual(counts)
```

    [1] 0.7258595

{{% /lectures/code %}}

## One recipe, three dishes

Look back at what we chose each time.

<div class="table-scroll">

| Question | Distribution | Link | Read `exp(b)` as |
|:---|:---|:---|:---|
| How much? | Normal | identity: \(\mu\) | (no `exp`: a difference) |
| Yes or no? | Bernoulli | logit: \(\log \frac{p}{1-p}\) | odds ratio |
| How many? | Poisson | log: \(\log \lambda\) | rate ratio |

</div>

Each model has three parts: a **distribution** for the outcome, a **linear
predictor** <span class="lc-nowrap">\(\beta_0 + \beta_1 x_1 + \dots\),</span> and a **link** that joins the
mean of the outcome to that predictor. This is the **generalised linear model**.
The data are never transformed; the link acts on the mean.

The ordinary line is its simplest member, with a normal outcome and a link that
does nothing. `glm()` agrees:

The same coefficients, including our impossible line. It was a generalised linear
model all along, with the wrong distribution and link for the job.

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

You now have an answer for the doctor. It is a risk, not a yes: with a threshold,
chosen for reasons we can state, it becomes one. Among these patients, men,
older patients, those with chest pain in exercise and those with a lower highest
heart rate are more often sick. The predicted risks match what happened, in the
same patients we used to build them.

"Splendid," says the doctor. "Write it up. I want to publish."

A folder from one clinic, decades old, with a label that was backwards, a model
tested on itself and an interaction we found by poking about. The doctor wants to
publish. [Would you believe this study?](/lectures/biostatistics/appraisal/)

## The family behind the recipe

This section is for the curious. The three distributions share one form, called
the **exponential family** (which is not the same as the exponential
distribution):

$$f(y \mid \eta) = h(y) \exp\{\eta^\top T(y) - A(\eta)\}$$

Here \(\eta\) is the **natural parameter**, \(T(y)\) is what the data contribute
to it, \(A(\eta)\) makes the probabilities add up to 1, and \(h(y)\) does not
involve the parameter.

**Bernoulli**, a single yes (<span class="lc-nowrap">\(y=1\))</span> or no (<span class="lc-nowrap">\(y=0\)):</span>

$$p^y (1-p)^{1-y} = \exp\left\{ y \log \frac{p}{1-p} + \log(1-p) \right\}$$

so <span class="lc-nowrap">\(\eta = \log \frac{p}{1-p}\),</span> <span class="lc-nowrap">\(T(y) = y\),</span>
\(A(\eta) = \log(1 + e^\eta)\) and <span class="lc-nowrap">\(h(y) = 1\).</span> The logit was there from the
start.

**Poisson**:

$$\frac{\lambda^y e^{-\lambda}}{y!} = \frac{1}{y!} \exp\{y \log \lambda - \lambda\}$$

so <span class="lc-nowrap">\(\eta = \log \lambda\),</span> <span class="lc-nowrap">\(T(y) = y\),</span> \(A(\eta) = e^\eta\) and
<span class="lc-nowrap">\(h(y) = 1/y!\).</span>

**Normal**, with both mean and variance as parameters:

$$\frac{1}{\sqrt{2\pi\sigma^2}} e^{-\frac{(y-\mu)^2}{2\sigma^2}} = \frac{1}{\sqrt{2\pi}} \exp\left\{ \frac{\mu}{\sigma^2} y - \frac{1}{2\sigma^2} y^2 - \frac{\mu^2}{2\sigma^2} - \log \sigma \right\}$$

so \(\eta = \left(\mu/\sigma^2,\; -1/(2\sigma^2)\right)\),
<span class="lc-nowrap">\(T(y) = (y, y^2)\),</span> \(h(y) = 1/\sqrt{2\pi}\) and

$$A(\eta) = \frac{\mu^2}{2\sigma^2} + \log\sigma = -\frac{\eta_1^2}{4\eta_2} - \frac{1}{2}\log(-2\eta_2)$$

In each case the natural parameter is built from the link we used: the logit for
Bernoulli, the log for Poisson, and for the normal mean, with the variance taken
as fixed, the mean itself up to a constant factor. These are the **canonical links**,
and they are the defaults in `glm()`.
