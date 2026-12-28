---
title: Nobody Told Me
description: >-
  Ask people if they have high blood pressure and you count one thing. Measure
  it and you count another. What a wrong answer does to a survey, and what it
  takes to repair it.
date: 2025-02-22T00:00:00.000Z
weight: 80
tags:
  - epidemiology
  - measurement-error
  - r
math: true
aliases:
  - /lectures/comm-epid/measurement/
  - /lectures/comm-epid/measurement/slide/
params:
  kind: lecture
---


Your survey forms are [checked and clean](/lectures/community-epidemiology/fieldwork/). The
health officer, who answers for everybody in the district, asks how many adults
have high blood pressure.

The district is invented and everybody in it is simulated, so we can do what no
health office can: question all 20,399 adults, and measure all
of them too.

Take one, a woman of
42. A **kader**, a village health volunteer, asks: "Has anybody
told you that your blood pressure is high?"

"No."

The cuff says 170 over 96, in millimetres of mercury
(mm Hg). High starts at 140 for the top number or 90 for the bottom one.

"No" was a true answer, for nobody had told
her. In this invented district
nobody forgets or fibs. "Still," says the health officer, "one question is cheap.
Can we not just count the yeses?" Can we trust what people tell us?

{{% lectures/code %}}

``` r
district <- read.csv("../../data/district.csv") # simulated
asked_one <- subset(district,
  sbp == 170 & told == 0 & age == 42)[1, ]
asked_one
```

         person household village    sex age wealth smoker sbp dbp told treated
    1516   1516       660       8 female  42      2      0 170  96    0       0

{{% /lectures/code %}}

## Counting the yeses falls short

Count first. Of every 100 simulated adults,
9 say yes.

To judge that count we need a yardstick. Ours is the cuff and the medicine box:
a reading of 140/90 or higher, or medicine for blood pressure. By it,
33 adults in 100 have high blood pressure, the
[prevalence](/lectures/community-epidemiology/frequency/). Asking puts it far too low. The
yardstick can err too, resting on one day, and we come back to that.

The rest of this course also counts anybody ever told
(32.8% of the district). Here the answer must stay out of
the yardstick, or the question would be marking its own exam.

{{% lectures/code %}}

``` r
# The yardstick: a high reading, or medicine for blood pressure
district$ref <- with(district,
  sbp >= 140 | dbp >= 90 | treated == 1)
mean(district$told) # said yes
```

    [1] 0.0873082

``` r
mean(district$ref)  # high or treated
```

    [1] 0.3272709

{{% /lectures/code %}}

## A question can miss in two ways

Think of a smoke alarm. It can stay silent while the kitchen burns, and it can
scream at a slice of toast. These are different faults.

A question used to find a condition is an alarm too. The adult says yes or no,
and has high pressure by the yardstick or not. That makes four kinds of people.

{{% lectures/table id="tbl-four" %}}

<div class="table-scroll">

| Yardstick       | Said yes | Said no |
|:----------------|---------:|--------:|
| High or treated |    1,758 |   4,918 |
| Neither         |       23 |  13,700 |

</div>

<!--slot-->
Table 1: Simulated district: almost every yes is right, but most high pressures answer no.
{{% /lectures/table %}}
{{% lectures/walkthrough id="1" %}}
How good is the question at finding high pressure?
<!--slot-->

1.  Count the adults whose pressure is high or treated.

    1,758 + 4,918 =
    6,676

2.  Ask what share of them said yes.

    1,758 / 6,676 = 26%

3.  Among all the others, ask what share said no.

    13,700 / 13,723 = 99.8%

{{% lectures/result %}}

The question finds 26 in 100 of those with high pressure, and
draws a false yes from 2 in 1,000 of the others.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{sensitivity} = \frac{\text{yes and high}}{\text{all high}}$$

$$\text{specificity} = \frac{\text{no and not high}}{\text{all not high}}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
yes <- district$told == 1
sens <- mean(yes[district$ref])   # found among those high
spec <- mean(!yes[!district$ref]) # "no" among those not high
c(sensitivity = sens, specificity = spec)
```

    sensitivity specificity 
      0.2633313   0.9983240 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The first share is the **sensitivity** of the question: of those who have the
condition, how many it catches. The second is its **specificity**: of those who
do not, how many it rightly leaves alone. Our alarm hardly ever screams at toast,
and it sleeps through most fires.

{{% lectures/keynumber %}}
26%
<!--slot-->

of the adults with high or treated blood pressure in the simulated district had
ever been told of it.

{{% /lectures/keynumber %}}

Much of even that comes from medicine. Only people who say yes are then asked
about it, so everybody on medicine counts as found: 1,419
of the 1,758. Set them aside.

Of the 5,257 with a high reading and no medicine, only
6 in 100 had been told. These are the people
the health officer most needs to find. A "no" must never be heard as "my
pressure is fine".

{{% lectures/code %}}

``` r
four <- table(high = district$ref, said_yes = district$told)
four
```

           said_yes
    high        0     1
      FALSE 13700    23
      TRUE   4918  1758

{{% lectures/then %}}
How good is the question at finding high pressure?
{{% /lectures/then %}}

``` r
untreated <- subset(district, treated == 0 & ref)
nrow(untreated)
```

    [1] 5257

``` r
mean(untreated$told)
```

    [1] 0.06448545

{{% /lectures/code %}}

## The same question, another answer

Does this question always miss three in four? Ask it somewhere else.

A national health survey in the United States, NHANES, asks much the same of
adults and then takes up to four readings.[^1] We use those of 18 and over,
examined in 2017 and 2018, who have an answer and readings, weighted to
[speak for US adults](/lectures/community-epidemiology/survey/).

<figure id="fig-places">
<img src="figures/fig-places-1.svg" alt="Bars of the share who said they had been told. In the simulated district, 26% of adults with high or treated pressure, 6% of those high and untreated, and 0.2% of those neither high nor treated. Among US adults, 77%, 27% and 9%." loading="lazy">
<figcaption>Figure 1: The share who say yes. The same question catches far more among US adults than in the simulated district.</figcaption>
</figure>

Among US adults with high or treated pressure, 77 in 100
had been told (plausible values 74 to
81, a 95% confidence interval), against
26 in the district. <a href="#fig-places" class="quarto-xref">Figure 1</a> also shows the figure without
medicine falling there, to 27.

The other fault moves the opposite way. Of US adults neither high nor treated,
9 in 100 said yes. They need not be wrong: somebody
may have told them, and on this day their readings were lower. Sometimes it is
the yardstick that errs.

What differs between the two places is mostly how many people with high pressure
somebody has already told.

{{% lectures/takeaway %}}

A question can only report what a person knows, so how well it works depends on
where you ask it.

{{% /lectures/takeaway %}}

The district's care was set near that of Indonesia's 2023 survey, where 26.9% of
adults with high blood pressure had ever been diagnosed.[^2] The US
figures tell us nothing about Indonesia.

{{% lectures/deeper %}}
The formal version: what to assume, how to report
<!--slot-->

Call the four cells \(a\) (yes, high), \(b\) (yes, not high), \(c\) (no, high)
and \(d\) (no, not high). Then

$$\text{Se} = \frac{a}{a+c}$$

$$\text{Sp} = \frac{d}{b+d}$$

The share who say yes, the *apparent prevalence*, is <span class="lc-nowrap">\((a+b)/n\).</span> The share high
by the reference is <span class="lc-nowrap">\((a+c)/n\).</span>

The two numbers can be trusted only so far as these hold:

- The reference is right. Errors in it are charged to the question.
- The reference is obtained without regard to the answer. Here it is not:
  treatment is only asked after a yes, so every treated person is a true positive
  by construction. This is **incorporation bias**, and it can raise sensitivity.
  Report the figure for untreated people beside it.
- Everybody, yes or no, gets the same reference. Checking mainly those who say
  yes distorts both numbers.
- The people studied are like the people the question will be used on.
  Sensitivity and specificity are not fixed properties of a question.

For a sample, give each with its count and a 95% confidence interval. In a survey
with strata and clusters, the interval must respect the design, as the code of
this section does.

A sentence for a paper: "Against a reference of measured blood pressure of 140/90
mm Hg or higher (mean of up to four readings, one visit) or current treatment,
self-report of a past diagnosis had a sensitivity of 77% (95% CI
74% to 81%) and a specificity of
91% (89% to
93%)." Add who had no reading.

What a yes or a no is worth for one person, the *predictive values*, depends also
on how common the condition is. That is the subject of the
[next chapter](/lectures/community-epidemiology/screening/).

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
bp <- read.csv("../../data/bp.csv") # US adults, 2017 and 2018
us <- subset(bp, !is.na(sbp) & !is.na(dbp) & !is.na(told))
us$ref <- with(us, sbp >= 140 | dbp >= 90 | treated %in% 1)
free <- !(us$treated %in% 1) # no medicine
nrow(us)
```

    [1] 5226

``` r
# A weighted share of y among some rows, with an interval that
# respects strata and sampling units (Taylor linearisation).
se_design <- function(z, data) {
  unit <- aggregate(z,
    list(psu = data$psu, h = data$stratum), sum)
  sqrt(sum(tapply(unit$x, unit$h, function(t) {
    length(t) / (length(t) - 1) * sum((t - mean(t))^2)
  })))
}
share <- function(y, among, data) {
  w <- data$weight * among
  p <- sum(w * y) / sum(w)
  list(p = p, z = w * (y - p) / sum(w))
}
freedom <- nrow(unique(us[c("stratum", "psu")])) -
  length(unique(us$stratum))
t95 <- qt(0.975, freedom)
limits <- function(s) s$p + c(-1, 1) * t95 * se_design(s$z, us)
us_sens <- share(us$told == 1, us$ref, us)
us_spec <- share(us$told == 0, !us$ref, us)
us_free <- share(us$told == 1, us$ref & free, us)
rbind(sensitivity = c(us_sens$p, limits(us_sens)),
      specificity = c(us_spec$p, limits(us_spec)),
      untreated = c(us_free$p, limits(us_free)))
```

                     [,1]      [,2]      [,3]
    sensitivity 0.7744110 0.7371664 0.8116556
    specificity 0.9095609 0.8920681 0.9270537
    untreated   0.2702050 0.1986309 0.3417791

``` r
library(ggplot2)
groups <- c("High or\ntreated", "High, not\ntreated", "Neither")
places <- c("District (simulated)", "US adults, 2017 to 2018")
said <- data.frame(
  place = factor(rep(places, each = 3), levels = places),
  group = factor(rep(groups, 2), levels = rev(groups)),
  yes = c(sens, mean(untreated$told), 1 - spec,
          us_sens$p, us_free$p, 1 - us_spec$p))
said$label <- ifelse(said$yes < 0.005, pct(said$yes, 1),
                     pct(said$yes))
ggplot(said, aes(100 * yes, group, fill = place)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = label), hjust = -0.15) +
  facet_wrap(~place, ncol = 1) +
  scale_fill_manual(values = c("#0f7981", "#8a4b00"),
                    guide = "none") +
  scale_x_continuous(limits = c(0, 92)) +
  labs(x = "Said yes, out of 100", y = NULL)
```

{{% /lectures/code %}}

## Repairing the count has a price

"If we know how the question errs," says the health officer, "can we not correct
for it?"

In principle, yes. Even if nobody had high pressure there would be some false
yeses: call that the floor. Each person who does have it raises the chance of a
yes, from the floor up to the sensitivity. So see how far the count stands above
the floor, and divide by the height of that step. This is the correction of Rogan
and Gladen.[^3]

The quick way is to borrow the US sensitivity and specificity. The answer is
then -0.5%, less than
nobody. By the US figures, a district without any high pressure would still give
9 yeses in 100, and ours gave
8.7. A borrowed correction can fail loudly like
this, or quietly, which is worse.

So the health officer has 400 adults drawn by lot, asked and measured: a
**validation study**.

{{% lectures/walkthrough id="2" %}}
What does the share of yeses become once corrected?
<!--slot-->

1.  In the sample, find the sensitivity.

    29 / 122 = 24%

2.  And the specificity: no false yes turned up.

    278 / 278 = 100%

3.  In 100, take the floor from the district's share of yeses.

    8.7 − 0 =
    8.7

4.  Divide by the height of the step.

    8.7 /
    0.238 = 36.7

{{% lectures/result %}}

The corrected share is 37%. The truth, by our yardstick, is
33%.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{true share} = \frac{\text{yes share} + \text{Sp} - 1}{\text{Se} + \text{Sp} - 1}$$

Se is the sensitivity and Sp the specificity, as fractions of one.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
set.seed(1)
check <- district[sample(nrow(district), 400), ]
found <- sum(check$told[check$ref])
high <- sum(check$ref)
right_no <- sum(1 - check$told[!check$ref])
se_hat <- found / high
sp_hat <- right_no / (400 - high)
fixed <- correct(mean(district$told), se_hat, sp_hat)
c(sens = se_hat, spec = sp_hat, corrected = fixed,
  direct = mean(check$ref))
```

         sens      spec corrected    direct 
    0.2377049 1.0000000 0.3672966 0.3050000 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

But those 400 people were measured. Their share with high or treated pressure,
30%, answers the question with no correction at all. Which
is better? We can draw 2,000 such samples and see.

Nineteen times in twenty, the corrected share fell between
25% and 46%, and the
plain share of the measured between 28% and
37%. By this route, asking 20,399
people did worse than counting the 400 who were measured.

The correction is touchy too. Keep the district's sensitivity, and change only
the specificity we assume.

<figure id="fig-correct">
<img src="figures/fig-correct-1.svg" alt="A rising line of the corrected share against the assumed specificity, from 90 to 100 percent. It is below zero near 90, about 17% at 95, 28% at 98, and 33% at the specificity of 99.8% found in the district." loading="lazy">
<figcaption>Figure 2: A small change in the assumed specificity moves the corrected share a long way. Simulated district, sensitivity held at 26%.</figcaption>
</figure>

In <a href="#fig-correct" class="quarto-xref">Figure 2</a>, a specificity of 98%, only two false yeses in 100 people without
high pressure, takes the answer from 33% to
28%. "Nearly 100%" is not precise
enough.

{{% lectures/deeper %}}
The correction: assumptions, interval, a better route
<!--slot-->

With the apparent prevalence <span class="lc-nowrap">\(\hat{q}\),</span> the estimate is

$$\hat{\pi} = \frac{\hat{q} + \text{Sp} - 1}{\text{Se} + \text{Sp} - 1}$$

It assumes that Se and Sp hold for the very people being corrected, and that the
question does better than chance (Se + Sp above 1). It can fall below 0 or above
1, which says that the assumed values do not fit the data.

The uncertainty of Se and Sp belongs in the interval. When they come from an
independent study, a large-sample variance is

$$\frac{V_q + \hat{\pi}^2 V_{Se} + (1-\hat{\pi})^2 V_{Sp}}{(\text{Se}+\text{Sp}-1)^2}$$

where <span class="lc-nowrap">\(V_q\),</span> \(V_{Se}\) and \(V_{Sp}\) are the variances of the three
estimates. It behaves badly when an observed specificity is exactly 100%, as in
64% of samples like ours, because its variance
then looks like zero. Resampling the same people cannot help, since they hold no
false yes. Use an exact or Wilson interval for the specificity, or a Bayesian
model.

Our validation people were drawn from the same district, which allows another
route. Among those who said yes, and among those who said no, take the share who
are high, and weight the two by the shares of yes and no in the whole district.
These shares are predictive values.

The estimates spread with a standard deviation of
2.1 points by this route,
2.4 by the direct count and
5.3 by Rogan and Gladen. With so weak a
question, the answers of everybody add only a little to the measured sample.

A sentence for a paper: "Self-reported prevalence was corrected for
misclassification by the method of Rogan and Gladen, with sensitivity and
specificity from a random validation sample of 400 adults; the interval reflects
their sampling error."

{{% lectures/code %}}

``` r
set.seed(2) # the same 2,000 samples as before
q <- mean(district$told)
other <- replicate(2000, {
  x <- district[sample(nrow(district), 400), ]
  q * mean(x$ref[x$told == 1]) +
    (1 - q) * mean(x$ref[x$told == 0])
})
sds <- c(predictive = sd(other), direct = sd(again["direct", ]),
         rogan_gladen = sd(again["corrected", ]))
sds
```

      predictive       direct rogan_gladen 
      0.02140207   0.02381371   0.05263027 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
correct <- function(said_yes, sens, spec) {
  (said_yes + spec - 1) / (sens + spec - 1)
}
correct(mean(district$told), us_sens$p, us_spec$p)
```

    [1] -0.004577538

{{% lectures/then %}}
What does the share of yeses become once corrected?
{{% /lectures/then %}}

``` r
set.seed(2)
again <- replicate(2000, {
  x <- district[sample(nrow(district), 400), ]
  se <- mean(x$told[x$ref])
  sp <- mean(1 - x$told[!x$ref])
  c(corrected = correct(mean(district$told), se, sp),
    direct = mean(x$ref), spec = sp)
})
spread <- apply(again, 1, quantile, c(0.025, 0.975))
spread
```

          corrected direct      spec
    2.5%  0.2537994 0.2800 0.9923664
    97.5% 0.4555426 0.3725 1.0000000

``` r
assumed <- seq(0.90, 1, 0.001)
line <- data.frame(spec = 100 * assumed,
  share = 100 * correct(mean(district$told), sens, assumed))
marks <- data.frame(spec = c(95, 98, 100 * spec))
marks$share <- 100 * correct(mean(district$told), sens,
                             marks$spec / 100)
marks$label <- paste0(num(marks$share), "%")
ggplot(line, aes(spec, share)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_point(data = marks, size = 3) +
  geom_text(data = marks, aes(label = label),
            hjust = 1.2, vjust = -0.4) +
  annotate("text", x = 100, y = 0, label = "nobody",
           hjust = 1, vjust = -0.5) +
  scale_x_continuous(breaks = seq(90, 100, 2)) +
  labs(x = "Specificity assumed (%)", y = "Corrected share (%)")
```

{{% lectures/then %}}
The correction: assumptions, interval, a better route
{{% /lectures/then %}}
{{% /lectures/code %}}

## Errors can bend a comparison

The health officer also wants to compare: women with men, town with village, old
with young. Take the mild case first, with invented numbers, where the question
errs equally in both groups.

{{% lectures/walkthrough id="3" %}}
What do equal errors do to a comparison?
<!--slot-->

1.  Of 1,000 old people 400 have high pressure, of 1,000 young people 200: twice
    as common. The question catches half of those who have it, and draws a false
    yes from 1 in 10 who do not.

2.  Count the yeses among the old.

    0.5 × 400 + 0.1 × 600 = 260

3.  And among the young.

    0.5 × 200 + 0.1 × 800 = 180

{{% lectures/result %}}

By asking, high pressure is 1.4 times as
common in the old, not 2 times.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
truly <- c(old = 400, young = 200) # out of 1,000 each
said <- 0.5 * truly + 0.1 * (1000 - truly)
said
```

      old young 
      260   180 

``` r
c(truly = unname(truly[1] / truly[2]),
  said = unname(said[1] / said[2]))
```

       truly     said 
    2.000000 1.444444 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

When the errors are the same in two groups, this ratio, the
[prevalence ratio](/lectures/community-epidemiology/association/), is usually pulled towards
1: the groups look more alike than they are.

The simulated district is not so polite. The question catches
32 in
100 women with high pressure and only
21 in 100
men.

<figure id="fig-groups">
<img src="figures/fig-groups-1.svg" alt="Four comparisons, each with a measured and an asked ratio. District, women to men, 0.93 measured and 1.4 asked. District, town to village, 1.2 and 1.7. District, old to young, 3.9 and 6.2. US adults, old to young, 8.3 and 4.5." loading="lazy">
<figcaption>Figure 3: Asking can stretch a ratio, shrink it or turn it round. The district is simulated. At 1 the two groups are alike; old means 60 and over, young under 40.</figcaption>
</figure>

Read the top line of <a href="#fig-groups" class="quarto-xref">Figure 3</a>. Measured, high pressure is a little *less*
common in women than in men. Asked, it is 1.4
times as common in women, and a health officer who trusted the answers would
think women carry the bigger burden. For town against village, and old against
young, asking exaggerates the district's ratios.

In the US it does the reverse for age: from
8.3 times as common in the old
(95% confidence interval 6.7 to
10) to
4.5
(3.7 to
5.6). The many young people with normal
pressure supply plenty of false yeses.

One sensitivity and one specificity for everybody would not turn women and men
back round. Each group needs its own, and so a much larger validation study.

{{% lectures/takeaway %}}

When a question errs differently in two groups, the comparison can stretch,
shrink or turn round.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
When equal errors do not pull towards one
<!--slot-->

The pull towards 1 is a statement about two groups and a yes or no, under
**non-differential** misclassification: the same sensitivity and specificity in
both, errors unrelated to the other things being measured, and a question better
than chance. It describes what happens on average; one small study can land
further from 1 by luck.

With a perfect specificity, both shares are multiplied by the same sensitivity.
Their ratio does not move at all, while their difference shrinks, in the
walkthrough's groups from 200 to 100 in 1,000.

A ratio and a difference in points need not move together. In the district,
town exceeds village by
7.0 points measured
and 4.6 asked:
the ratio is stretched while the difference shrinks, because asking sees so few
cases.

With three or more levels, or errors in one measure that go with errors in
another, even equal error rates can push an estimate away from no difference.
With unequal error rates, **differential** misclassification, no direction can be
promised. Recall bias, in [case-control studies](/lectures/community-epidemiology/case-control/),
is the best known case.

The US intervals in the text come from linearising the logarithm of each ratio.
The district figures describe every adult in it, so they carry no sampling error.

{{% lectures/code %}}

``` r
c(ratio = (0.5 * 0.4) / (0.5 * 0.2),
  difference = 0.5 * 0.4 - 0.5 * 0.2)
```

         ratio difference 
           2.0        0.1 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
villages <- read.csv("../../data/villages.csv") # simulated
district$town <- villages$urban[district$village]
# How many times as common in the first group as in the second
times <- function(x, first, second, w = rep(1, nrow(x))) {
  one <- function(y) {
    weighted.mean(y[first], w[first]) /
      weighted.mean(y[second], w[second])
  }
  c(measured = one(x$ref), asked = one(x$told))
}
ratios <- rbind(
  women = times(district, district$sex == "female",
                district$sex == "male"),
  town = times(district, district$town == 1, district$town == 0),
  old = times(district, district$age >= 60, district$age < 40),
  us_old = times(us, us$age >= 60, us$age < 40, us$weight))
ratios
```

            measured    asked
    women  0.9317801 1.412461
    town   1.2321438 1.655056
    old    3.8755149 6.200542
    us_old 8.2975130 4.527743

``` r
ratio_limits <- function(y) {
  a <- share(y, us$age >= 60, us)
  b <- share(y, us$age < 40, us)
  se <- se_design(a$z / a$p - b$z / b$p, us)
  exp(log(a$p / b$p) + c(-1, 1) * t95 * se)
}
rbind(measured = ratio_limits(us$ref),
      asked = ratio_limits(us$told))
```

                 [,1]     [,2]
    measured 6.694934 10.28370
    asked    3.672627  5.58196

``` r
what <- c("District:\nwomen to men", "District:\ntown to village",
          "District:\nold to young", "US:\nold to young")
dots <- data.frame(
  what = factor(rep(what, 2), levels = rev(what)),
  how = factor(rep(c("Measured", "Asked"), each = 4),
               levels = c("Measured", "Asked")),
  ratio = c(ratios[, "measured"], ratios[, "asked"]))
dots$label <- as.character(signif(dots$ratio, 2))
dots$above <- ifelse(dots$how == "Asked", -0.9, 1.9)
moved <- data.frame(what = factor(what, levels = rev(what)),
                    from = ratios[, "measured"],
                    to = ratios[, "asked"])
ggplot(dots, aes(ratio, what, colour = how)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_segment(data = moved, inherit.aes = FALSE,
               aes(x = from, xend = to, y = what, yend = what),
               colour = "#787d85",
    arrow = grid::arrow(length = grid::unit(7, "pt"))) +
  geom_point(aes(shape = how), size = 3.5) +
  geom_text(aes(label = label, vjust = above),
            show.legend = FALSE) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_log10(breaks = c(1, 2, 4, 8), limits = c(0.75, 10)) +
  labs(x = "Times as common", y = NULL, colour = NULL,
       shape = NULL)
```

{{% lectures/then %}}
When equal errors do not pull towards one
{{% /lectures/then %}}
{{% /lectures/code %}}

## The cuff wobbles too

A measure is **valid** when it hits what you are after, and **reliable** when
doing it again gives the same result. A cuff that always reads 10 too high is
reliable and not valid. We asked nobody twice, so of the question's
[reliability](/lectures/psychological-statistics/reliability/) we know nothing.

Pressure itself moves from minute to minute and from day to day. In a second
simulation on top of the first, we treat each adult's top number as the usual
one, and let each day and each reading push it up or down, typically by 6 mm Hg
each. Those sizes are our assumption, not a measurement.

Of the adults at 140 or more at one visit with a single reading, about
31 in 100 come in under 140 at the next. With the mean
of three readings it is still 27. More readings calm
the wobble between readings, and can do nothing about the wobble between days.

So one high reading is not a diagnosis. It is a reason to measure again on
another day, and whoever measured owes the person the number and a place to have
it checked. Some of the question's "errors" are the yardstick's.

{{% lectures/code %}}

``` r
set.seed(3)
n <- nrow(district)
visit <- function(readings) {
  day <- rnorm(n, 0, 6) # shared by all readings of a visit
  noise <- replicate(readings, rnorm(n, 0, 6))
  district$sbp + day + rowMeans(as.matrix(noise))
}
back <- function(readings) { # high once, not high next time
  first <- visit(readings)
  second <- visit(readings)
  mean(second[first >= 140] < 140)
}
flip <- c(one = back(1), three = back(3))
flip
```

          one     three 
    0.3119497 0.2719022 

{{% /lectures/code %}}

## Those who did not answer

In the district everybody answered and held out an arm, because we wrote it that
way. Real people are out, busy or unwilling.

In the US figures, 297 people who came to the examination and
answered lack a full reading, about 4 adults
in 100. Fewer of them said yes, 27% against 32%,
but putting them back moves the share of yes only from 31.9% to
31.7%.

Their pressure is another matter: apart from those on medicine, nobody knows it.
The share high or treated could be anything from
32.8% to 36.2%, against
33.4% among those measured. And those who never came to the
examination are not here at all; the survey's weights try to make up for them.

How many are missing is only half of the matter. The other half is how different
they are. A low response rate does not by itself make an answer biased, nor does
a high one make it safe.[^4]

{{% lectures/deeper %}}
What a missing answer can do
<!--slot-->

If a share \(m\) of people did not respond, the mean of those who did differs
from the mean of everybody by

$$\bar{y}_{r} - \bar{y} = m \, (\bar{y}_{r} - \bar{y}_{m})$$

where \(\bar{y}_{r}\) is the mean of the responders and \(\bar{y}_{m}\) that of
the missing. The bias is zero when the two are alike, whatever \(m\) is. Since
\(\bar{y}_{m}\) is usually unknown, show what it would take to change the
conclusion, as with the two extremes above. Report how many were invited, how
many answered, how many were measured, and how the missing differ in age and
sex.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
answered <- subset(bp, !is.na(told))
gone <- is.na(answered$sbp) | is.na(answered$dbp)
w <- answered$weight
c(people = sum(gone), share = weighted.mean(gone, w))
```

          people        share 
    297.00000000   0.04326998 

``` r
yes_with <- weighted.mean(answered$told[!gone], w[!gone])
yes_without <- weighted.mean(answered$told[gone], w[gone])
yes_all <- weighted.mean(answered$told, w)
c(with = yes_with, without = yes_without, all = yes_all)
```

         with   without       all 
    0.3185878 0.2738080 0.3166502 

``` r
m <- weighted.mean(gone, w)
seen <- weighted.mean(us$ref, us$weight)
# those known to be on medicine are high by the yardstick anyway
known <- weighted.mean(answered$treated[gone] %in% 1, w[gone])
range_all <- (1 - m) * seen + m * c(lowest = known, highest = 1)
range_all
```

       lowest   highest 
    0.3278485 0.3624011 

{{% /lectures/code %}}

## Asking cannot replace the cuff

So, can we trust what people tell us? Trust the answer to the question that was
asked. "Has anybody told you?" reports what somebody has been told, not what the
cuff would say.

Real people can also forget, misunderstand or say what they think we want to
hear. Nothing here shows how often.

Asking shows who knows. It cannot stand in for measuring: in our simulated
district it misses about 3 in 4 of those with high
pressure and turns the comparison of women with men around, and the cheap repair
did not help.

"So," says the health officer, "should we measure everybody? A machine on every
market square." We will try that, in
[Test Everybody?](/lectures/community-epidemiology/screening/)

[^1]: National Center for Health Statistics. *National Health and Nutrition
    Examination Survey*, 2017 to 2018, public use files. US government data.
    <https://wwwn.cdc.gov/nchs/nhanes/>

[^2]: Muharram, F. R., Widyahening, I. S., & Danaei, G. (2025).
    Hypertension care performance in Indonesia: evidence from three waves of
    nationally representative cross-sectional surveys. *BMJ Open*, 15(12),
    e109588. <https://doi.org/10.1136/bmjopen-2025-109588>

[^3]: Rogan, W. J., & Gladen, B. (1978). Estimating prevalence from the
    results of a screening test. *American Journal of Epidemiology*, 107(1),
    71-76. <https://doi.org/10.1093/oxfordjournals.aje.a112510>

[^4]: Groves, R. M. (2006). Nonresponse rates and nonresponse bias in
    household surveys. *Public Opinion Quarterly*, 70(5), 646-675.
    <https://doi.org/10.1093/poq/nfl033>
