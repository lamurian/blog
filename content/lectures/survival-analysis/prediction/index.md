---
title: What Do We Tell This Patient?
description: >-
  A patient asks how long. We say what a model can honestly answer, test its
  forecasts on patients from another country, find that the order holds and the
  numbers do not, and repair them.
date: 2021-11-27T00:00:00.000Z
weight: 130
tags:
  - survival-analysis
  - r
math: true
aliases:
  - /lectures/survival/prediction/
  - /lectures/survival/prediction/slide/
params:
  kind: lecture
---


"A patient asked me, 'And I? How long do I have?'" says the doctor. "The
patient is back at four. What do I say?"

The question lands on you, who look after the numbers at [the heart
clinic](/lectures/survival-analysis/time-zero/). This patient has just been
operated on, elsewhere, for breast cancer. The clinic's folder of 303 heart
patients cannot help, since it holds nothing about what came after their
examination.

The patient is invented, so that nobody's own story is told. The cancer was also
found in three lymph nodes, which doctors call **positive nodes**. The tumour
measured between 2 and 5 centimetres and was of grade 3. **Grade** says how
abnormal the cells look, and 3 is the most abnormal. The plan is chemotherapy
and no hormone treatment. "A number," says the doctor, "is all I ask."

{{% lectures/code %}}

``` r
library(survival)
library(ggplot2)
# one outcome and one time limit for both files: the first of
# return of the cancer and death, within five years
five_years <- function(d, days, happened) {
  d$years <- pmin(days / 365.25, 5)
  d$event <- ifelse(days / 365.25 <= 5, happened, 0)
  d
}
# Rotterdam: only patients with positive nodes, as in Germany
home <- rotterdam[rotterdam$nodes > 0, ]
home <- five_years(home,
  ifelse(home$recur == 1, home$rtime, home$dtime),
  pmax(home$recur, home$death))
away <- five_years(gbsg, gbsg$rfstime, gbsg$status)
# one coding for both
away$size <- cut(away$size, c(0, 20, 50, Inf),
                 labels = levels(home$size))
home$grade3 <- as.numeric(home$grade == 3)
away$grade3 <- as.numeric(away$grade == 3)
away$chemo <- 1 # the German trial gave it to everybody
c(rotterdam = nrow(home), events = sum(home$event))
```

    rotterdam    events 
         1546       859 

``` r
c(germany = nrow(away), events = sum(away$event))
```

    germany  events 
        686     285 

{{% /lectures/code %}}

## One number is not an answer

Others have been where the patient is now. Of the 2,982
patients with breast cancer in a Rotterdam tumour bank, we take the
1,546 with positive nodes, operated on between 1978
and 1993.[^1] For each we time the first of two events, the
cancer coming back or death, and we follow nobody past five years. Some deaths
in the file are dated after the last check for a return, and we count them.

Only 25 of them match the patient in nodes, size, grade and
treatment, too few to go on. So all of them help, through a [Cox
model](/lectures/survival-analysis/cox/) of nodes, size, grade, the tumour's
receptors for the hormone progesterone (the patient's are middling), hormones
and chemotherapy.

The doctor wants a time, so we try that first. The model's curve for people like
the patient falls to one half at 4.8 years. "So about
5 years," says the doctor. <a href="#fig-hundred" class="quarto-xref">Figure 1</a> shows what that sentence
throws away.

<figure id="fig-hundred">
<img src="figures/fig-hundred-1.svg" alt="A grid of 100 squares. 10 are marked year 1, 15 year 2, 11 year 3, 9 year 4 and 6 year 5. The other 49, blank, are alive with no return of the cancer after five years." loading="lazy">
<figcaption>Figure 1: One hundred people like the patient, by the model. A number is the year in which the cancer came back or the person died; 49 are alive with no return after five years.</figcaption>
</figure>

In the first year 10 of the hundred have the cancer back, or die, and
in the second another 15. At the other end, 49 pass five
years with no return.

{{% lectures/keynumber %}}
49
<!--slot-->

of 100 people like the patient are alive with no return of the cancer five years
after the operation, by the Rotterdam model. Values from
44 to 55 are plausible (a 95%
confidence interval).

{{% /lectures/keynumber %}}

The interval is doubt about the share, and more patients would narrow it. Which
of the hundred the patient will turn out to be is another doubt, and a million
patients would not settle it. The share can at least be tested.

{{% lectures/deeper %}}
The model written out, and the choices behind it
<!--slot-->

The model says that a patient with measurements \(x\) is free of both events at
time \(t\) with probability

$$S(t \mid x) = S_0(t)^{\exp(\beta^\top x)}$$

\(S_0\) is the [baseline](/lectures/survival-analysis/cox/) curve, \(\beta\) the weights,
\(\beta^\top x\) the score. Anybody who is to use or test the model needs
**both**. Here \(S_0(5) = 0.592\) for the reference patient (one positive
node, a tumour up to 2 cm, grade 2, no receptor, no treatment), and the
patient's score is 0.30.

**Same patients, same outcome.** The German file holds only patients with
positive nodes, so we kept only those in Rotterdam. In Germany each record
runs to the first of return, death and last contact. Royston and Altman, and
McLernon and colleagues, used these two files to show how a model is tested. In
Rotterdam some deaths are on file from after the day the watch for a return had
stopped, as [Time That Stretches](/lectures/survival-analysis/aft/) warns. We
count them, as McLernon and colleagues do. Tumour size comes in three classes in
Rotterdam, so we cut the German millimetres the same way, and we set grades 1
and 2 against grade 3.

Stopping the watch at the last check for a return instead changes the count of
events from 859 to 853, and little
else.

**Treatment** was not drawn by lot in Rotterdam. Its weights say how treated and
untreated patients fared there, which is not what a treatment does. **Age** is
left out; a flexible curve for it changes the ranking very little. **Constant
ratios** are doubtful. If the ratios truly stayed the same, data straying from
that this far would be very rare
(p \< 0.001).
The test points most at the receptor, and also at nodes, size and chemotherapy. We forecast one fixed year, five,
and check the forecasts against what happened.

{{% lectures/code %}}

``` r
table_of <- function(m) {
  round(cbind(ratio = exp(coef(m)), exp(confint(m))), 2)
}
table_of(model)
```

                 ratio 2.5 % 97.5 %
    log(nodes)    1.56  1.44   1.68
    size20-50     1.26  1.07   1.50
    size>50       1.67  1.36   2.05
    grade3        1.30  1.10   1.55
    log(pgr + 1)  0.92  0.90   0.95
    hormon        0.61  0.51   0.72
    chemo         0.68  0.58   0.79

``` r
base <- basehaz(model, centered = FALSE)
H0 <- max(base$hazard) # cumulative baseline hazard at 5 years
x <- model.matrix(~ log(nodes) + size + grade3 + log(pgr + 1) +
                  hormon + chemo, her)[, -1]
lp <- sum(coef(model) * x)
c(S0 = exp(-H0), score = lp, hers = exp(-H0)^exp(lp))
```

           S0     score      hers 
    0.5923410 0.3023745 0.4923503 

``` r
cox.zph(model)
```

                 chisq df       p
    log(nodes)   11.37  1 0.00075
    size          8.31  2 0.01572
    grade3        1.68  1 0.19491
    log(pgr + 1) 26.05  1 3.3e-07
    hormon        1.16  1 0.28112
    chemo        10.03  1 0.00154
    GLOBAL       49.10  7 2.2e-08

``` r
r0 <- rotterdam[rotterdam$nodes > 0, ]
late <- with(r0, recur == 0 & death == 1 & rtime < dtime)
strict <- five_years(r0,
  ifelse(r0$recur == 1 | late, r0$rtime, r0$dtime),
  ifelse(r0$recur == 1 | late, r0$recur, r0$death))
strict$grade3 <- as.numeric(strict$grade == 3)
other <- update(model, data = strict)
c(events = sum(strict$event),
  concordance = concordance(other)$concordance)
```

         events concordance 
    853.0000000   0.6913115 

``` r
with_age <- update(model, . ~ . + splines::ns(age, 3))
round(c(without_age = concordance(model)$concordance,
        with_age = concordance(with_age)$concordance), 3)
```

    without_age    with_age 
          0.691       0.693 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
model <- coxph(Surv(years, event) ~ log(nodes) + size + grade3 +
  log(pgr + 1) + hormon + chemo, data = home,
  x = TRUE, model = TRUE)
round(exp(coef(model)), 2)
```

      log(nodes)    size20-50      size>50       grade3 log(pgr + 1)       hormon 
            1.56         1.26         1.67         1.30         0.92         0.61 
           chemo 
            0.68 

``` r
her <- data.frame(nodes = 3, grade3 = 1, pgr = 40,
  size = factor("20-50", levels(home$size)),
  hormon = 0, chemo = 1)
curve <- survfit(model, newdata = her)
S <- summary(curve, times = 1:5)$surv
round(100 * S)
```

    [1] 90 75 64 55 49

``` r
quantile(curve, probs = c(0.25, 0.5))$quantile
```

          25       50 
    2.001369 4.788501 

``` r
kinds <- c(paste("Year", 1:5), "No return")
grid <- data.frame(x = (0:99) %% 10, y = 9 - (0:99) %/% 10,
  kind = factor(rep(kinds, people), kinds))
grid$mark <- c(1:5, "")[grid$kind]
grid$ink <- ifelse(grid$kind %in% kinds[1:3], "w", "d")
ggplot(grid, aes(x, y)) +
  geom_tile(aes(fill = kind), colour = "white", linewidth = 1.2) +
  geom_text(aes(label = mark, colour = ink)) +
  scale_fill_manual(values = c("#5a2f00", "#8a4b00", "#a9631a",
    "#d9a05b", "#eccb9c", "#0f7981")) +
  scale_colour_manual(values = c(w = "white", d = "black"),
                      guide = "none") +
  guides(fill = guide_legend(nrow = 2)) +
  coord_equal(expand = FALSE) +
  labs(x = NULL, y = NULL, fill = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% lectures/then %}}
The model written out, and the choices behind it
{{% /lectures/then %}}
{{% /lectures/code %}}

## Who is in more danger?

Take two patients. The one to whom the model gives the lower share should be
the first to have the cancer come back, or die. <a href="#fig-five" class="quarto-xref">Figure 2</a> shows five real patients from
Rotterdam, picked by hand, each with the model's forecast.

<figure id="fig-five">
<img src="figures/fig-five-1.svg" alt="Five horizontal lines over five years. A, forecast 44, ends in a cross at 1.2 years. B, 56, ends in an open circle at 1.8 years. C, 62, a cross at 2.4. D, 34, a cross at 3.7. E, 70, reaches five years." loading="lazy">
<figcaption>Figure 2: Five patients and what the model said: how many of 100 like each would be alive with no return at five years. A cross is a return or a death.</figcaption>
</figure>

B was lost to view, still free of both events when the record stops. Such a time
is [**censored**](/lectures/survival-analysis/time-zero/).

{{% lectures/walkthrough id="1" %}}
How often does the model get the order right?
<!--slot-->

1.  Five patients make ten pairs. In each we ask who had the event first.

2.  Three pairs cannot say. B was lost at 1.8 years, before
    C, D or E had reached an end, so B's event may have come before or after.

    so B with C, D and E are set aside

3.  B with A can say, because A's event came first, while B was still free.

    10 − 3 = 7 usable pairs

4.  In a usable pair the model is right if the one who was first had the lower
    share. It is wrong twice. D was given 34, less than A and C
    were given, yet lasted longer than both.

    right in 5 of 7

{{% lectures/result %}}

The order is right in 0.71 of the usable pairs.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$C = \frac{\text{right pairs}}{\text{usable pairs}}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
pairs <- t(combn(5, 2))
first <- ifelse(five$years[pairs[, 1]] < five$years[pairs[, 2]],
                pairs[, 1], pairs[, 2])
then <- rowSums(pairs) - first
usable <- five$event[first] == 1
right <- usable & five$share[first] < five$share[then]
c(pairs = nrow(pairs), usable = sum(usable), right = sum(right),
  concordance = sum(right) / sum(usable))
```

          pairs      usable       right concordance 
     10.0000000   7.0000000   5.0000000   0.7142857 

``` r
concordance(Surv(years, event) ~ share, data = five)$concordance
```

    [1] 0.7142857

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This share is the **concordance**, or C-index. A coin scores 0.5 and a perfect
order 1. It is cousin to the
[area under the curve](/lectures/artificial-intelligence/evaluation/) for yes or
no outcomes.

Over all 1,546 patients it is 0.69 (95%
interval 0.67 to 0.71), far
better than a coin and far from sure. The score is fair only if the patients
lost to view went on as the others did.

{{% lectures/code %}}

``` r
forecast <- function(d) {
  drop(summary(survfit(model, newdata = d), times = 5)$surv)
}
home$share <- forecast(home)
# five real patients from Rotterdam, picked by hand
five <- home[match(c(1854, 1225, 1328, 2942, 56), home$pid), ]
five$who <- LETTERS[1:5]
five$said <- round(100 * five$share)
five[, c("who", "years", "event", "said")]
```

         who    years event said
    2799   A 1.188227     1   44
    1771   B 1.793292     0   56
    1534   C 2.406571     1   62
    2465   D 3.655031     1   34
    888    E 5.000000     0   70

``` r
ends <- c("Return or death", "Lost to view", "Free at 5")
five$end <- factor(ifelse(five$event == 1, ends[1],
  ifelse(five$years < 5, ends[2], ends[3])), ends)
five$name <- factor(paste0(five$who, ": ", five$said),
  rev(paste0(five$who, ": ", five$said)))
ggplot(five, aes(y = name)) +
  geom_segment(aes(x = 0, xend = years, yend = name),
               linewidth = 1.2, colour = "grey55") +
  geom_point(aes(years, shape = end), size = 3.6, stroke = 1.4) +
  scale_shape_manual(values = c(4, 1, 16)) +
  labs(x = "Years since the operation", y = "Patient: forecast",
       shape = NULL) +
  guides(shape = guide_legend(nrow = 2))
```

{{% lectures/then %}}
How often does the model get the order right?
{{% /lectures/then %}}

``` r
at_home <- concordance(model)
ci_of <- function(cc) {
  cc$concordance + c(0, -1.96, 1.96) * sqrt(cc$var)
}
round(ci_of(at_home), 3)
```

    [1] 0.691 0.673 0.709

{{% /lectures/code %}}

## The model has seen these patients

That score flatters, since the same patients set the weights and then graded
them. The flattery is called **optimism**. As in
[Does It Work in Budapest?](/lectures/statistics/selection/), we measure it with
the [bootstrap](/lectures/statistics/bootstrap/), which redraws the patients
many times and fits the model afresh to each draw.

Taking optimism off moves the score from 0.691 to
0.689. Seven weights and
859 events leave little room for flattery. The corrected
score still speaks only for new patients from the same place and years.

{{% lectures/deeper %}}
Concordance with censoring, and optimism with 100 patients
<!--slot-->

**Weighting.** The pairs that can be used depend on when people are lost to
view, so two studies with the same patients and other follow-up can score
differently. Uno and colleagues give each pair a weight that removes this.[^2]

At home it hardly matters, since few are lost before five years. The score
asks only about order. Multiply every share by one half and it does not move.

**Optimism**, step by step: redraw, refit every weight, score the new model on
its redraw and on the original patients, average the differences over many
redraws, subtract. We test the recipe where we can see the truth. Take 100
Rotterdam patients, build the same model on them, and keep the other
1,446 to see how it really does. Repeat 25 times.

On its own 100 patients the model scores 0.69 on
average, on the others 0.66. The bootstrap, which
never saw the others, says 0.65.

{{% lectures/code %}}

``` r
round(c(plain = at_home$concordance,
  uno = concordance(model, timewt = "n/G2")$concordance), 3)
```

    plain   uno 
    0.691 0.690 

``` r
set.seed(14)
small <- suppressWarnings(replicate(25, {
  i <- sample(nrow(home), 100)
  few <- home[i, ]
  m <- update(model, data = few)
  own <- concordance(m)$concordance
  c(own = own, corrected = own - optimism(few, 100),
    others = c_of(-predict(m, newdata = home[-i, ],
                           type = "lp"), home[-i, ]))
}))
round(rowMeans(small), 3)
```

          own corrected    others 
        0.694     0.650     0.662 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
c_of <- function(score, d) { # higher score, longer free
  concordance(Surv(years, event) ~ score, data = d)$concordance
}
optimism <- function(d, B) {
  mean(replicate(B, {
    again <- d[sample(nrow(d), replace = TRUE), ]
    m <- update(model, data = again)
    concordance(m)$concordance -
      c_of(-predict(m, newdata = d, type = "lp"), d)
  }))
}
set.seed(13)
gain <- optimism(home, 200)
c(apparent = at_home$concordance, optimism = gain,
  corrected = at_home$concordance - gain)
```

       apparent    optimism   corrected 
    0.690917411 0.002328713 0.688588698 

{{% lectures/then %}}
Concordance with censoring, and optimism with 100 patients
{{% /lectures/then %}}
{{% /lectures/code %}}

## Sent to another country

The harder test is **external validation**. We take the finished model to
patients from elsewhere and change no weight. These are the
686 patients of a German breast cancer trial, run from 1984 to
1989 by the German Breast Cancer Study Group, all with positive nodes.

In <a href="#tbl-who" class="quarto-xref">Table 1</a> they differ from the Rotterdam patients. Every arm of the trial had
chemotherapy.[^3] Patients who refused to have their treatment drawn
by lot chose one themselves.[^4]

{{% lectures/table id="tbl-who" %}}

<div class="table-scroll">

| Of 100 patients   | Rotterdam | Germany |
|:------------------|----------:|--------:|
| Grade 3           |        76 |      23 |
| Had chemotherapy  |        38 |     100 |
| Had hormones      |        22 |      36 |
| Tumour up to 2 cm |        32 |      26 |

</div>

<!--slot-->
Table 1: Two groups of patients with positive nodes, in every 100.
{{% /lectures/table %}}

The files cannot say whether the tumours differed so much in grade or the
pathologists judged them differently.

The order holds. The concordance in Germany is
0.68 (0.65 to
0.71), about what it was at home.

{{% lectures/code %}}

``` r
who <- function(d) {
  100 * c(mean(d$grade3), mean(d$chemo), mean(d$hormon),
          mean(d$size == "<=20"))
}
round(rbind(rotterdam = who(home), germany = who(away)))
```

              [,1] [,2] [,3] [,4]
    rotterdam   76   38   22   32
    germany     23  100   36   26

``` r
away$share <- forecast(away)
abroad <- concordance(Surv(years, event) ~ share, data = away)
round(ci_of(abroad), 3)
```

    [1] 0.685 0.655 0.715

{{% /lectures/code %}}

## The right order, the wrong numbers

The patient will hear "49 in 100" and no ranking, so the number
has to come true. This is **calibration**. Of those told
60 in 100, about 60 in 100 should be free of both events at five years.

So we cut each country's patients into fifths by forecast, and set each fifth's
average forecast beside the share in fact free. We read that share from a
[Kaplan-Meier curve](/lectures/survival-analysis/curves/), which allows for
people lost to view.

<figure id="fig-calib">
<img src="figures/fig-calib-1.svg" alt="Predicted against observed share alive without return at five years. The five Rotterdam points lie on or near the diagonal. All five German points lie below it, by 9 to 13 points in 100." loading="lazy">
<figcaption>Figure 3: Forecast against what happened, in five groups from the worst forecast to the best, with 95% confidence intervals. On the dashed line the two agree.</figcaption>
</figure>

At home the points of <a href="#fig-calib" class="quarto-xref">Figure 3</a> sit close to the line. In Germany every point
lies below it. Over all the German patients the model said
59 in 100 would be free at five years, and
49 were (95% interval 45 to
54).

Concordance cannot see this, because lowering every forecast keeps the order.
We cannot say why the German patients did worse. Treatment was not drawn by lot
in Rotterdam, and drugs, doses and grading may have differed.

{{% lectures/takeaway %}}

In Germany the model kept its order (concordance
0.68, at home 0.69) and
promised too much. It said 59 in 100 would be free at
five years, and 49 were.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
km5 <- function(d) {
  summary(survfit(Surv(years, event) ~ 1, data = d),
          times = 5, extend = TRUE)
}
fifths <- function(d, share) {
  group <- cut(rank(share, ties.method = "first"), 5)
  do.call(rbind, lapply(split(seq_along(share), group),
    function(i) {
      seen <- km5(d[i, ])
      data.frame(said = mean(share[i]), seen = seen$surv,
                 low = seen$lower, high = seen$upper)
    }))
}
cal_home <- fifths(home, home$share)
cal_away <- fifths(away, away$share)
round(100 * cal_away)
```

                said seen low high
    (0.315,138]   31   22  14   33
    (138,275]     51   39  29   51
    (275,412]     63   54  45   65
    (412,549]     71   60  51   70
    (549,687]     80   69  60   80

``` r
round(100 * c(said = mean(away$share), seen = km5(away)$surv))
```

    said seen 
      59   49 

``` r
both <- rbind(cbind(cal_home, place = "Rotterdam"),
              cbind(cal_away, place = "Germany"))
ggplot(both, aes(100 * said, 100 * seen, colour = place,
                 shape = place)) +
  geom_abline(linetype = "dashed") +
  geom_linerange(aes(ymin = 100 * low, ymax = 100 * high)) +
  geom_point(size = 3) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_shape_manual(values = c(17, 16)) +
  coord_equal(xlim = c(0, 90), ylim = c(0, 90)) +
  labs(x = "Forecast (in 100)", y = "Happened (in 100)",
       colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## Keep the order, move the level

The weights still order the German patients well. What is off is the level,
which sits in the [baseline](/lectures/survival-analysis/cox/), the curve that
everybody shares. Changing the baseline and leaving the weights alone is
**recalibration**.

{{% lectures/walkthrough id="2" %}}
What becomes of the patient's forecast in Germany?
<!--slot-->

1.  Watch each German patient as long as the file does, up to five years, and add
    up the danger the Rotterdam model gave each over that time. The sum is the
    number of events the model expected.

    211 events expected

2.  Count what happened.

    285 events seen

3.  Every hazard was too small by the same factor, we suppose.

    285 / 211 = 1.35

4.  Multiplying a hazard by a number raises the share still free to that power.

    0.49 to the power 1.35 = 0.38

{{% lectures/result %}}

The 49 in 100 would read about 38 in 100 among
patients like those in the German trial.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$S_{\text{new}}(5) = S(5)^{\,O/E}$$

\(O\) is the number of events seen, \(E\) the number expected.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
expected <- sum(predict(model, newdata = away, type = "expected"))
push <- sum(away$event) / expected
c(seen = sum(away$event), expected = expected, factor = push)
```

          seen   expected     factor 
    285.000000 210.637267   1.353037 

``` r
c(rotterdam = S[5], germany = S[5]^push)
```

    rotterdam   germany 
    0.4923503 0.3833854 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

One factor for all five years is a crude repair. We can also rebuild the whole
baseline from the German patients and keep each patient's score. <a href="#fig-curves" class="quarto-xref">Figure 4</a>
shows why one might.

<figure id="fig-curves">
<img src="figures/fig-curves-1.svg" alt="Three falling curves over five years. What happened and the Rotterdam forecast agree for the first year, then the forecast stays higher, ending at 59 against 49 percent. The curve with a German baseline follows what happened and ends at 48 percent." loading="lazy">
<figcaption>Figure 4: German patients: what happened, the average forecast as brought from Rotterdam, and the same forecasts on a German baseline.</figcaption>
</figure>

The Rotterdam forecast was right for a year, and the gap opens later. With a
German baseline the patient's figure is 36 in 100, close to the
38 of the single factor. Both repairs learnt from what
happened to the German patients, so they still need a test on later ones.

{{% lectures/deeper %}}
Calibration in numbers, and two repairs
<!--slot-->

The **calibration slope** is the weight a Cox model in the new patients gives to
the old score. 1 is just right, below 1 means that the forecasts are spread too
wide. Here it is 1.04 (95% confidence interval
0.85 to 1.24), so we left the
weights alone. The level is what failed. In the five groups the largest gap
falls from 13 points in 100
to 4 with one factor. Many
Germans are lost before five years, so the weighting of the concordance matters
a little more here: with Uno's weights it is 0.67.

The new baseline is Breslow's estimate with the old score as an **offset**, a
term whose weight is fixed at 1. We work it out by hand: `basehaz` on such a
model gives the hazard at the average offset, not at a score of 0.

**Without treatment.** A model that leaves out hormones and chemotherapy
happens to match the German level.

It ranks less well at home, which is where we chose. Picking it now, because it
suits the German numbers, would turn the test into part of the building.

**Acting on a forecast** is a further question, about whether it does more good
than treating everybody or nobody. A **decision curve** asks it. McLernon and
colleagues drew one for a simpler model carried between these two files. At the
thresholds they chose, it found no gain in Germany.[^5]

**For a paper.** "In external validation the concordance was
0.68. Mean predicted five-year recurrence-free
survival was 59% and observed
49%, with a calibration slope of
1.04." Publish the weights and the baseline, say who was
studied and when, and show the calibration plot.

{{% lectures/code %}}

``` r
slope <- coxph(Surv(years, event) ~ score, data = away)
table_slope <- c(coef(slope), confint(slope))
round(table_slope, 2)
```

    score             
     1.04  0.85  1.24 

``` r
uno <- concordance(Surv(years, event) ~ share, data = away,
                   timewt = "n/G2")$concordance
round(c(plain = abroad$concordance, uno = uno), 3)
```

    plain   uno 
    0.685 0.668 

``` r
cal_one <- fifths(away, away$share^push)
cal_new <- fifths(away, away$new)
round(100 * cbind(seen = cal_away$seen,
  carried = cal_away$said, one_factor = cal_one$said,
  baseline = cal_new$said))
```

         seen carried one_factor baseline
    [1,]   22      31         21       19
    [2,]   39      51         41       38
    [3,]   54      63         53       51
    [4,]   60      71         63       61
    [5,]   69      80         73       72

``` r
bare <- update(model, . ~ . - hormon - chemo)
bare_away <- drop(summary(survfit(bare, newdata = away),
                          times = 5)$surv)
round(c(concordance_home = concordance(bare)$concordance,
        forecast_germany = 100 * mean(bare_away)), 3)
```

    concordance_home forecast_germany 
               0.676           49.364 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
away$score <- predict(model, newdata = away, type = "lp")
# the German baseline: at each event time, events shared out
# over the hazard of everybody still watched (Breslow)
when <- sort(unique(away$years[away$event == 1]))
H <- cumsum(sapply(when, function(t) {
  sum(away$years == t & away$event == 1) /
    sum(exp(away$score[away$years >= t]))
}))
new_share <- function(t, score) {
  exp(-c(0, H)[findInterval(t, when) + 1] * exp(score))
}
away$new <- new_share(5, away$score)
her_new <- new_share(5, predict(model, her, type = "lp"))
round(100 * c(average = mean(away$new), hers = her_new))
```

    average  hers.1 
         48      36 

``` r
t5 <- seq(0, 5, 0.05)
km <- survfit(Surv(years, event) ~ 1, data = away)
carried <- survfit(model, newdata = away)
lines3 <- c("What happened", "Forecast from Rotterdam",
            "With a German baseline")
drawn <- data.frame(years = rep(t5, 3),
  free = 100 * c(
    summary(km, times = t5)$surv,
    rowMeans(summary(carried, times = t5)$surv),
    sapply(t5, function(t) mean(new_share(t, away$score)))),
  line = factor(rep(lines3, each = length(t5)), lines3))
ggplot(drawn, aes(years, free, colour = line)) +
  geom_line(aes(linetype = line, linewidth = line)) +
  scale_colour_manual(values = c("grey65", "#8a4b00", "#0f7981")) +
  scale_linetype_manual(values = c("solid", "longdash", "22")) +
  scale_linewidth_manual(values = c(2.4, 0.9, 1)) +
  coord_cartesian(ylim = c(30, 100)) +
  labs(x = "Years since the operation",
       y = "Free of both (%)", colour = NULL,
       linetype = NULL, linewidth = NULL) +
  guides(colour = guide_legend(ncol = 1),
         linetype = guide_legend(ncol = 1),
         linewidth = guide_legend(ncol = 1))
```

{{% lectures/then %}}
Calibration in numbers, and two repairs
{{% /lectures/then %}}
{{% /lectures/code %}}

## One score for both

Ranking and calibration are separate questions, and one number can answer to
both. Take each forecast as a share, and what happened as 1 for free of both at
five years and 0 for not. The average squared gap between the two is the **Brier
score**, and smaller is better. Saying "50 in 100" to everybody scores exactly
0.25.

For B we do not know whether the answer is 1 or 0. Graf and colleagues showed a
way round.[^6] B's place is shared among those watched longer.

{{% lectures/walkthrough id="3" %}}
What is the Brier score of the five patients?
<!--slot-->

1.  A, C and D had the event, so their answer is 0. E was free at five years, so
    E's answer is 1.

2.  B was lost at 1.8 years. A's event came earlier and is
    counted as it is. B's one place goes in thirds to C, D and E, the three still
    watched, who each count for 1⅓.

    weights of 1 for A, 0 for B and 1⅓ for C, D and E

3.  Square the gap between answer and forecast.

    A 0.19, C 0.38

    D 0.12, E 0.09

4.  Add them up with their weights and divide by five patients.

    0.98 in all

    0.98 / 5 = 0.20

{{% lectures/result %}}

The Brier score of the five is 0.20.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{BS} = \frac{1}{n} \sum_{i=1}^{n} w_i \,(y_i - \hat S_i)^2$$

\(y_i\) is the answer, \(\hat S_i\) the forecast, \(w_i\) the weight.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
weight <- c(1, 0, 4, 4, 4) / c(1, 1, 3, 3, 3)
free <- as.numeric(five$years == 5)
gap <- (free - five$said / 100)^2
round(cbind(weight, free, said = five$said / 100, gap), 3)
```

         weight free said   gap
    [1,]  1.000    0 0.44 0.194
    [2,]  0.000    0 0.56 0.314
    [3,]  1.333    0 0.62 0.384
    [4,]  1.333    0 0.34 0.116
    [5,]  1.333    1 0.70 0.090

``` r
# with the forecasts unrounded, and then from the package
sum(weight * (free - five$share)^2) / 5
```

    [1] 0.1980995

``` r
brier(model, times = 5, newdata = five)$brier
```

    [1] 0.1980995

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

A score means little on its own, so we set it beside a forecast that gives
everybody the share in fact free.

{{% lectures/table id="tbl-brier" %}}

<div class="table-scroll">

| Patients              | Model | Same for all | Better by |
|:----------------------|------:|-------------:|----------:|
| Rotterdam             | 0.208 |        0.246 |       16% |
| Germany, as brought   | 0.223 |        0.250 |       11% |
| Germany, new baseline | 0.210 |        0.250 |       16% |

</div>

<!--slot-->
Table 2: Brier scores at five years. Smaller is better.
{{% /lectures/table %}}

In <a href="#tbl-brier" class="quarto-xref">Table 2</a> the model removes 16% of that forecast's error at
home, 11% carried to Germany and 16% with a
German baseline, which is useful and modest. No model scores 0. A forecast that
is exactly right says "60 in 100", and each person then turns out to be one of
the 60 or one of the 40.

{{% lectures/deeper %}}
The weights, a second computation, and a truth we know
<!--slot-->

Let \(G(u)\) be the share not yet lost to view just before time <span class="lc-nowrap">\(u\),</span> from a
Kaplan-Meier curve with "lost" as the event. At horizon <span class="lc-nowrap">\(t\):</span>

$$w_i = \begin{cases}
  1 / G(T_i) & \text{event at } T_i \le t \\
  1 / G(t) & \text{free at } t \\
  0 & \text{lost before } t
\end{cases}$$

This is **inverse probability of censoring weighting**. It takes for granted that
loss to view has nothing to do with the outlook. The `brier` function of the
`survival` package does the same.

The intervals are wide: the German patients can place the share of error removed
only between 9 and
22% (the baseline held fixed).

**A truth we know.** We **simulate** 20,000 invented patients whose true five-year
shares we set ourselves, and lose many to view. The forecast is the truth
itself.

With the weights the score is 0.204, and with every outcome seen
0.205: the weights give back what censoring took. The perfect
forecast still scores far from 0, and its concordance is
0.68. For simulated patients with a score of 0, one in
ten has died by 0.8 years and one in ten is still alive at
16 years, though the model of them is exact.

{{% lectures/code %}}

``` r
pkg <- brier(model, times = 5, newdata = away)
round(c(ours = scores["carried", 1], package = pkg$brier), 4)
```

    ours.carried      package 
          0.2235       0.2235 

``` r
set.seed(15)
boot <- replicate(500, {
  b <- away[sample(nrow(away), replace = TRUE), ]
  c(model = brier_at(b, b$new), skill = 1 -
      brier_at(b, b$new) / flat(b))
})
round(apply(boot, 1, quantile, c(0.025, 0.975)), 3)
```

          model skill
    2.5%  0.193 0.095
    97.5% 0.225 0.225

``` r
# SIMULATED patients: the forecast is exactly right
set.seed(16)
n <- 20000
score <- rnorm(n, 0, 0.7)
death <- rexp(n, 0.14 * exp(score))
lost <- runif(n, 0, 12)
sim <- data.frame(years = pmin(death, lost, 5),
                  event = as.numeric(death <= pmin(lost, 5)))
truth <- exp(-0.14 * exp(score) * 5)
c(censored = mean(sim$event == 0 & sim$years < 5),
  weighted = brier_at(sim, truth),
  all_seen = mean(((death > 5) - truth)^2),
  concordance = c_of(truth, sim))
```

       censored    weighted    all_seen concordance 
      0.2915000   0.2038087   0.2053295   0.6776321 

``` r
q <- exp(c(early = log(-log(0.9)), late = log(-log(0.1)))) / 0.14
q # years by which 10% and 90% of one kind of patient have died
```

         early       late 
     0.7525751 16.4470364 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
brier_at <- function(d, share, t = 5) {
  lost <- d$event == 0 & d$years < t
  # G(u): share not yet lost to view just before u
  cens <- survfit(Surv(d$years, lost) ~ 1)
  G <- stepfun(cens$time, c(1, cens$surv), right = TRUE)
  free <- d$years >= t
  w <- ifelse(d$event == 1, 1 / G(d$years),
              ifelse(free, 1 / G(t), 0))
  mean(w * (free - share)^2)
}
flat <- function(d) brier_at(d, rep(km5(d)$surv, nrow(d)))
scores <- rbind(
  home = c(brier_at(home, home$share), flat(home)),
  carried = c(brier_at(away, away$share), flat(away)),
  repaired = c(brier_at(away, away$new), flat(away)))
skill <- 1 - scores[, 1] / scores[, 2]
round(cbind(scores, skill), 3)
```

                         skill
    home     0.208 0.246 0.157
    carried  0.223 0.250 0.106
    repaired 0.210 0.250 0.160

{{% lectures/then %}}
The weights, a second computation, and a truth we know
{{% /lectures/then %}}
{{% /lectures/code %}}

## Before the patient returns

"So what do I say?" asks the doctor. First ask how much the patient wants to
hear. A chance for one single person easily confuses,[^7] so speak of
100 people and say both sides. Give no date, since 5 years was
only the middle of a wide spread, and say nothing about what a treatment would
do.

"And if the patient asks for the best and the worst?" Then give a range. Among
people with cancer that cannot be cured, many want the likely, the best and the
worst case.[^8]

The doctor should also know that for such a patient in the German trial the
figure was nearer 36 than 49. Care has changed
since these operations of 1978 to 1993, and a real
patient today needs figures from people treated lately. With the invented
patient we go on.

## The patient comes back

At four the patient sits down. "And I?"

The doctor answers in the words that the two of you have agreed.

> "We cannot know what will happen to you. Of 100 people like you, we would
> expect about 49 to be alive with no sign of the cancer returning
> five years after the operation, and about 51 to have
> had it return, or to have died. We cannot tell which group you will be in."

[^1]: Royston, P., & Altman, D. G. (2013). External validation of a Cox
    prognostic model: principles and methods. *BMC Medical Research
    Methodology*, 13, 33. <https://doi.org/10.1186/1471-2288-13-33>

[^2]: Uno, H., et al. (2011). On the C-statistics for evaluating overall
    adequacy of risk prediction procedures with censored survival data.
    *Statistics in Medicine*, 30(10), 1105-1117.
    <https://doi.org/10.1002/sim.4154>

[^3]: Schumacher, M., et al. (1994). Randomized 2 x 2 trial evaluating
    hormonal treatment and the duration of chemotherapy in node-positive breast
    cancer patients. *Journal of Clinical Oncology*, 12(10), 2086-2093.
    <https://doi.org/10.1200/JCO.1994.12.10.2086>

[^4]: Schmoor, C., Olschewski, M., & Schumacher, M. (1996). Randomized and
    non-randomized patients in clinical trials: experiences with comprehensive
    cohort studies. *Statistics in Medicine*, 15(3), 263-271.
    <https://doi.org/10.1002/(SICI)1097-0258(19960215)15:3%3C263::AID-SIM165%3E3.0.CO;2-K>

[^5]: McLernon, D. J., et al. (2023). Assessing performance and clinical
    usefulness in prediction models with survival outcomes: practical guidance
    for Cox proportional hazards models. *Annals of Internal Medicine*, 176(1),
    105-114. <https://doi.org/10.7326/M22-0844>

[^6]: Graf, E., Schmoor, C., Sauerbrei, W., & Schumacher, M. (1999).
    Assessment and comparison of prognostic classification schemes for survival
    data. *Statistics in Medicine*, 18(17-18), 2529-2545.
    [doi:10.1002/(sici)1097-0258(19990915/30)18:17/18\<2529::aid-sim274\>3.0.co;2-5](https://doi.org/10.1002/%28sici%291097-0258%2819990915/30%2918:17/18%3C2529::aid-sim274%3E3.0.co;2-5)

[^7]: Gigerenzer, G., & Edwards, A. (2003). Simple tools for
    understanding risks: from innumeracy to insight. *BMJ*, 327(7417), 741-744.
    <https://doi.org/10.1136/bmj.327.7417.741>

[^8]: Kiely, B. E., Stockler, M. R., & Tattersall, M. H. (2011). Thinking
    and talking about life expectancy in incurable cancer. *Seminars in
    Oncology*, 38(3), 380-385.
    <https://doi.org/10.1053/j.seminoncol.2011.03.007>
