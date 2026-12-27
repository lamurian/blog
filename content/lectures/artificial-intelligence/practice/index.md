---
title: Who Answers for It?
description: >-
  The model is good, and on Monday it could be switched on. Before that we ask
  whom it fails, whose records it holds, and who will notice when it goes wrong
  without a word. The folder goes back on the shelf with an answer.
date: 2022-04-23T00:00:00.000Z
weight: 80
tags:
  - machine-learning
  - ethics
  - study-design
  - r
math: true
params:
  kind: lecture
---


"Suppose we switch it on next Monday," says the doctor. "And then it misses somebody.
Who answers for it?"

It is a quiet afternoon. The model is our own, a
[logistic regression](/lectures/biostatistics/glm/) that turns seven measurements into a
chance of heart disease, a **risk**. Its alarm starts at 50%, and it did about as
well as anything else we tried. The salesperson's
brochure has gone to the paper bin, and nothing stands between us and Monday but this
question.

## Good on average

*Whom* does it miss? A bus line can be on time for most riders and still leave one village
waiting at the stop.

The [90 patients we locked in a drawer](/lectures/artificial-intelligence/workflow/) for a
final test held too few ill women to say anything. So we use the whole folder, with **cross-validation**: deal the
patients into ten groups, and let each be judged by a model that learnt from the other
nine.

Judged this way, it is right for 76 patients in 100. Now
count only the ill.

{{% lectures/walkthrough id="1" %}}
How many of the ill patients does the model find?
<!--slot-->

1.  Ill men with an alarm.

    84 / 114 = 74%

2.  Ill women with an alarm.

    12 / 24 = 50%

3.  Put everybody together.

    96 / 138 = 70%

{{% lectures/result %}}

"It finds 70% of the ill" is true, and it is mostly
about the men: they are 114 of the 138.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{sensitivity} = \frac{\text{ill and alarmed}}{\text{all ill}}$$

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

This share is called **sensitivity**. For an ill woman, being found is a coin toss.

<figure id="fig-groups">
<img src="figures/fig-groups-1.svg" alt="Three points with horizontal lines through them. Everybody lies at 70% and men at 74%, with short lines. Women lie at 50%, with a long line from 29% to 71%." loading="lazy">
<figcaption>Figure 1: The model finds fewer of the ill women. The lines are 95% confidence intervals.</figcaption>
</figure>

With only 24 ill women, their share is uncertain. Plausible values
run from 29% to 71% (a 95% confidence interval, the long line in
<a href="#fig-groups" class="quarto-xref">Figure 1</a>). The true gap may be smaller, or larger.

{{% lectures/takeaway %}}

An average describes the group that is largest.

{{% /lectures/takeaway %}}

So choose the groups that matter before you look, and report each. We can check sex and age, but not
income, language or skin colour, which nobody wrote down. A gap you have not measured is not a gap
you do not have. Why, then, does it miss more of the women?

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see the biostatistics course
heart$disease <- factor(heart$target == 0,
                        labels = c("no", "yes"))
heart <- heart[, c("disease", "age", "sex", "trestbps", "chol",
                   "thalach", "exang", "oldpeak")]
ill <- heart$disease == "yes"
who <- factor(heart$sex, labels = c("women", "men"))

set.seed(1)
fold <- sample(rep(1:10, length.out = nrow(heart)))
risk <- numeric(nrow(heart))
for (f in 1:10) {
  model <- glm(disease ~ ., binomial, heart[fold != f, ])
  risk[fold == f] <- predict(model, heart[fold == f, ],
                             type = "response")
}
found <- function(group) {
  n <- sum(ill & group)
  k <- sum(risk[ill & group] >= 0.5)
  ci <- binom.test(k, n)$conf.int
  data.frame(ill = n, found = k, share = k / n,
             low = ci[1], high = ci[2])
}
groups <- rbind(everybody = found(TRUE),
                women = found(who == "women"),
                men = found(who == "men"))
round(groups, 2)
```

              ill found share  low high
    everybody 138    96  0.70 0.61 0.77
    women      24    12  0.50 0.29 0.71
    men       114    84  0.74 0.65 0.81

``` r
library(ggplot2)
names_of <- paste0(c("Everybody", "Women", "Men"), "\n",
                   groups$found, " of ", groups$ill)
groups$who <- factor(names_of, rev(names_of))
ggplot(groups, aes(share, who)) +
  geom_pointrange(aes(xmin = low, xmax = high),
                  colour = "#0f7981", linewidth = 1) +
  scale_x_continuous(limits = c(0, 1),
                     labels = function(x) paste0(100 * x, "%")) +
  labs(x = "Share of ill patients found", y = NULL)
```

{{% /lectures/code %}}

## How it got that way

Nobody told the machine to neglect women. It learnt that from the pile of
records. Among our women
25% are ill, among our men
55%, so a woman starts with a low risk and needs strong
signs to be believed. And the pile is not the world. Somebody chose whom to send to a
heart clinic. If women were sent later, or for other complaints, the machine would repeat that
decision with the calm of a calculator.

The answers a model learns from can carry a habit too. A widely used American program
chose patients for extra care by predicting who would *cost* most. Less was being spent on
Black patients who were just as ill, so many were passed over.[^1] And hiding
sex from a model does not cure this: other measurements can
give it away, and you can no longer check.

Could we lower the bar for women? The **threshold** is the risk that sets off the alarm.
At 30% for them, the model finds 19 of the
24 ill women instead of 12, for
12 false alarms instead of 5. That
may well be right. But now a woman at a risk of 35% is called in, and a man at 35% is not.

It has been proved that, when a disease is commoner in one group, an imperfect model
cannot be fair in every sense at once.[^2] Someone must choose which kind of
fairness matters, and that is not a calculation.

{{% lectures/deeper %}}
How the groups were judged, other thresholds, and fairness
<!--slot-->

The ten groups, or **folds**, were dealt at random, once. Each model is a logistic
regression on the same seven measurements: age, sex, resting blood pressure, cholesterol,
highest heart rate, pain on exercise and the dip in the heart tracing. The diagnosis in
this copy of the file is written the wrong way round, and we use the
[repaired one](/lectures/biostatistics/independence/).

The intervals are exact binomial (Clopper-Pearson) intervals. They treat each patient as
a separate trial. They leave out that the models would differ if they had learnt from
other people.

The gap between women and men has an interval too.

Men are found more often by 24
points. With the usual correction for small counts, plausible values run from about
0 to 48 points. A
gap near nothing is not ruled out, and neither is one twice as large.

{{% lectures/table id="tbl-threshold" %}}

<div class="table-scroll">

| Alarm from a risk of | Ill women found (of 24) | Healthy women alarmed (of 72) |
|--------------------:|----------------------:|----------------------------:|
|                  50% |                      12 |                             5 |
|                  30% |                      19 |                            12 |
|                  20% |                      21 |                            20 |

</div>

<!--slot-->
Table 1: A lower threshold for women finds more ill women and alarms more healthy ones.
{{% /lectures/table %}}

Other thresholds for women are in <a href="#tbl-threshold" class="quarto-xref">Table 1</a>. They were tried on the same patients that
we count. One picked because it
looks good here will probably look a little worse on new patients.

In the American program the **label**, the answer the model was taught, was cost. It
seemed a fair stand-in for illness, and it is easy to count. At the same score, Black
patients were considerably sicker. By the authors' estimate, putting this right would
raise the share of Black patients among those given extra help from 17.7% to 46.5%.

For fairness we might wish for three things: a risk of 30% means the same for a woman as
for a man; ill women and ill men get the same risk on average; and so do healthy women and
healthy men. Their names are **calibration within groups**, **balance for the positive
class** and **balance for the negative class**. All three together are possible only if
the model is never wrong, or if the disease is equally common in both groups. We have
neither.

{{% lectures/code %}}

``` r
two <- prop.test(groups[c("men", "women"), "found"],
                 groups[c("men", "women"), "ill"])
round(100 * two$conf.int)
```

    [1]  0 48
    attr(,"conf.level")
    [1] 0.95

{{% /lectures/code %}}
{{% /lectures/deeper %}}

But why did it miss one particular woman?

{{% lectures/code %}}

``` r
at <- function(line) {
  alarm <- risk[who == "women"] >= line
  c(line = line, found = sum(alarm & ill[who == "women"]),
    false_alarms = sum(alarm & !ill[who == "women"]))
}
rbind(at(0.5), at(0.3), at(0.2))
```

         line found false_alarms
    [1,]  0.5    12            5
    [2,]  0.3    19           12
    [3,]  0.2    21           20

{{% lectures/then %}}
How the groups were judged, other thresholds, and fairness
{{% /lectures/then %}}
{{% /lectures/code %}}

## Ask it why

Take the ill woman to whom the model gave the lowest risk. Picture a tug of war over her
risk. It starts where a patient with average measurements would stand, and each of her
seven measurements pulls, towards healthy or towards ill.

<figure id="fig-why">
<img src="figures/fig-why-1.svg" alt="Seven bars to the left and right of zero. The four longest, for being a woman, a top heart rate of 174, no dip on the heart tracing and no pain on exercise, all point left, towards healthy. Cholesterol and blood pressure barely point left. Only age points right, towards ill, and barely." loading="lazy">
<figcaption>Figure 2: Almost every pull on this ill woman’s risk goes towards healthy. A longer bar is a stronger pull.</figcaption>
</figure>

The model that would run on Monday, fitted on the whole folder, gives her
4%. She is a woman, her heart
rate went high, her heart tracing (ECG) showed no dip and she had no pain on exercise
(<a href="#fig-why" class="quarto-xref">Figure 2</a>). Nearly everything about her said healthy, and she was ill.

The explanation is perfectly correct. It explains the *model*. It says nothing about her
heart, and a low risk is not a clean bill of health.

{{% lectures/deeper %}}
Adding up the pulls, and models where you cannot
<!--slot-->

The pulls are on the scale of the **log odds**: the logarithm of the chance of being ill
divided by the chance of being healthy. On this scale the model simply adds. One pull is
the weight of a measurement times how far the patient lies from the average:

$$\text{pull}_j = b_j \, (x_j - \bar{x}_j)$$

The patient with average measurements stands at a risk of
45%. Her pulls add up to -3.05 in log
odds, which takes her down to 4%. In the
cross-validation, where she was judged by a model that had never seen her, she got
3%.

A forest of decision trees or a deep network needs extra tools for such a picture, and
they give only an approximation. They are good for catching nonsense, such as a
[mark in the corner of an X-ray](/lectures/artificial-intelligence/neural-networks/). They
are not a reason to believe.

{{% lectures/code %}}

``` r
average <- data.frame(t(colMeans(heart[, -1])))
start <- predict(model, average)
round(c(start = start[[1]], pulls = sum(push),
        end = start[[1]] + sum(push)), 2)
```

    start pulls   end 
    -0.19 -3.05 -3.24 

``` r
round(100 * plogis(c(start[[1]], start[[1]] + sum(push))))
```

    [1] 45  4

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
model <- glm(disease ~ ., binomial, heart)
missed <- which(ill & who == "women")
missed <- missed[which.min(risk[missed])]
values <- unlist(heart[missed, -1])
push <- coef(model)[-1] * (values - colMeans(heart[, -1]))
round(cbind(value = values, push), 2)
```

             value  push
    age         57  0.05
    sex          0 -1.18
    trestbps   130 -0.02
    chol       236 -0.06
    thalach    174 -0.73
    exang        0 -0.47
    oldpeak      0 -0.64

``` r
bars <- data.frame(push, what = c(
  paste("Age", values[["age"]]),
  "Being a woman",
  paste("Blood pressure", values[["trestbps"]]),
  paste("Cholesterol", values[["chol"]]),
  paste("Top heart rate", values[["thalach"]]),
  "No pain on exercise",
  "No dip on tracing"))
bars$side <- ifelse(bars$push < 0, "healthy", "ill")
ggplot(bars, aes(push, reorder(what, abs(push)), fill = side)) +
  geom_col(width = 0.6) +
  geom_vline(xintercept = 0) +
  scale_fill_manual(values = c(healthy = "#0f7981",
                               ill = "#8a4b00"), guide = "none") +
  scale_x_continuous(limits = c(-1.3, 1.3)) +
  labs(x = "Towards healthy  |  towards ill", y = NULL) +
  theme(axis.text.x = element_blank())
```

{{% lectures/then %}}
Adding up the pulls, and models where you cannot
{{% /lectures/then %}}
{{% /lectures/code %}}

## Taking off the name is not enough

To use or check the model elsewhere, we would share the folder. It holds no names, so
surely it is anonymous? Think of the guessing game in which each answer
knocks faces off the board until one is left. Suppose someone knows a few facts about a
neighbour. How many of our patients are the only one who fits?

With age and sex alone, 5 patients in 100 are the only one who
fits.
Add the blood pressure, and it is 78. Then add
cholesterol.

{{% lectures/keynumber %}}
100%
<!--slot-->

of our patients are the only one with their age, sex, blood pressure and cholesterol.

{{% /lectures/keynumber %}}

What makes data useful also points to a person. So data travel under rules: patients
should know what their records are used for, the law often requires that they agree or can
object, and one shares as little as will do, with named people, for a stated purpose.
Sometimes the data stay at home and the model travels from hospital to hospital
(**federated learning**). Even then, a trained model may give away something about its
patients.

{{% lectures/code %}}

``` r
alone <- function(...) {
  facts <- paste(...)
  round(100 * mean(!facts %in% facts[duplicated(facts)]))
}
with(heart, c(
  age_sex = alone(age, sex),
  plus_pressure = alone(age, sex, trestbps),
  plus_cholesterol = alone(age, sex, trestbps, chol)))
```

             age_sex    plus_pressure plus_cholesterol 
                   5               78              100 

{{% /lectures/code %}}

## So who answers?

Not the machine. It cannot be sorry, and it cannot be struck off.

Rules differ between countries and keep changing, so look yours up. Usually a program that helps to diagnose or treat counts as a medical device, which must be shown to be safe
before it is sold. The European Union's AI Act of 2024 calls many of these high-risk, and
demands that people can oversee and overrule them.[^3]

A person who *can* overrule must also be *able* to. A smoke alarm that shrieks at every
slice of toast soon loses its battery. Give a tired doctor four hundred alarms a day, and
they will click them away (**alarm fatigue**). Give them a machine that is right nineteen
times, and they will wave the twentieth through (**automation bias**). "A human checks it"
is no protection against either. Oversight needs time, the reasons behind the number, and
a department head who does not frown at "I disagreed".

So write down, before Monday, who chose the threshold, who acts on an alarm, who may switch
the thing off and whom the patient can ask. Our answer to the doctor: "You do, for the
patient. We do, for the model." That works only if both of us know it.

## It takes more than a programmer

Nobody in this story could have done it alone. The costliest mistakes sit between two chairs. The programmer does not know that our
diagnosis was written backwards, the doctor does not know that it matters, and each
supposes the other has checked. A model learns a backwards answer just as happily, and
[scores just as well](/lectures/artificial-intelligence/evaluation/). So begin together,
with the question and not with the model, and agree on words early.

{{% lectures/deeper %}}
Who knows what
<!--slot-->

Each of them catches something the others miss. And agreeing on words matters: "sensitivity" and "recall" are
the same thing, and "significant" is not the same thing to everyone.

<div class="table-scroll">

| Who | Knows | In our story |
|:-----------------------|:-----------------------|:-----------------------|
| Doctor, nurse | what can be acted on, and when | what is ready when the test ends |
| Patient | what a mistake costs | what a false alarm does to a life |
| Data manager | how a number got into the table | a 4 that means "missing" |
| Statistician | what the numbers can bear | 24 ill women are few |
| Engineer | how it runs, and how it breaks | Monday at eight o'clock |
| Ethics, law | what is allowed, and owed | who may see the folder |

</div>
{{% /lectures/deeper %}}

## Read it as if a stranger had sent it

A warning system for sepsis, a dangerous
reaction of the body to infection, was running in hundreds of American hospitals when a
university hospital tested it on its own patients. It missed 67 in 100 of those with
sepsis, while raising alarms for 18 in 100 of all patients. Its score for telling them
apart, the [area under the ROC curve](/lectures/artificial-intelligence/evaluation/), was
0.63, where guessing gets 0.5.[^4]

So before you use a model, or believe a paper about one, ask:

1.  **Question.** Who would do what differently because of it?
2.  **Patients.** Who did it learn from, and do they resemble yours?
3.  **Label.** What was predicted, and who decided the truth?
4.  **Timing.** Was everything it uses known at the moment of use?
5.  **Drawer.** Were the test patients kept away from every step?
6.  **Elsewhere.** Was it tested in other places, by other people?
7.  **Numbers.** How often does it miss (sensitivity), or raise a false alarm
    (specificity)? Do its risks come true (calibration)? With intervals?
8.  **Groups.** For whom does it do worse?
9.  **Rival.** Is it better than a simple rule, or than what you do now?
10. **Benefit.** Has anyone shown that patients fare better with it?

The last is the hardest and the rarest. A better score is not yet a better outcome, and
only a trial can show the step from one to the other. Authors have checklists too:
TRIPOD+AI for prediction models, CONSORT-AI for trials.[^5] Suppose ours passes. Are
we done?

## Monday, and the Mondays after

We **simulate** our first forty weeks, each with fifty patients drawn from our folder. In
week 26 the laboratory starts to report cholesterol in another unit, mmol/L, and nobody
tells us. A cholesterol of 236 arrives as 6. A nurse would
raise an eyebrow. The machine has none, and lowers the risk.

<figure id="fig-drift">
<img src="figures/fig-drift-1.svg" alt="Dots for forty weeks. Up to week 25 they scatter around 42%, between dashed lines at 21% and 63%, except that week 25 itself lies just above the upper one. After a vertical line where the unit changes, they drop to around 25%, and 4 of them fall below the lower dashed line." loading="lazy">
<figcaption>Figure 3: Simulated: alarms drop once the unit changes (upright line). Dashed lines mark what the first twenty weeks lead us to expect.</figcaption>
</figure>

Alarms fall from 43 patients in 100 to
25, on average. No error, no message: the machine goes on giving
neat answers, and the ill keep coming.

In <a href="#fig-drift" class="quarto-xref">Figure 3</a> the drop is plain, because somebody drew the chart. Single weeks say less.
Only 4 of the 15 bad weeks fall below the lower dashed line, and
the first week to cross a line was week
25, when nothing was wrong. Yet all 15 lie
at or below the old average. Watch the pattern, not one week.

{{% lectures/takeaway %}}

A model can go wrong without saying a word.

{{% /lectures/takeaway %}}

Units, devices, patients and treatments change. This is
**drift**, and every model has it coming. So keep watching what goes in, what comes out
and, once the diagnosis is known, how often it was right. Retraining makes a new model,
which starts again at the top of the list.

{{% lectures/deeper %}}
How the limits were drawn
<!--slot-->

This is a **control chart**, borrowed from factories. With \(p\) the average share of
alarms in the first twenty weeks, here 42%, and 50 patients a week, the limits
are three standard errors on each side:

$$p \pm 3 \sqrt{\frac{p (1 - p)}{50}}$$

That gives 21% and 63%. With nothing wrong, a week rarely falls
outside them, but it can, as week 25 did. Such charts often also treat a long run of weeks on one
side of the average as a signal, so that a shift too small to cross a line still shows.

The patients of each week are drawn from the folder, with repeats, so the simulation shows
the effect of the unit and of chance, and nothing else that happens in a real clinic.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(1)
alarms <- sapply(1:40, function(week) {
  patients <- heart[sample(nrow(heart), 50, replace = TRUE), ]
  if (week >= 26) patients$chol <- patients$chol / 38.67
  mean(predict(model, patients, type = "response") >= 0.5)
})
usual <- mean(alarms[1:20])
band <- usual + c(-3, 3) * sqrt(usual * (1 - usual) / 50)
round(c(before = mean(alarms[1:25]), after = mean(alarms[26:40]),
        low = band[1], high = band[2]), 2)
```

    before  after    low   high 
      0.43   0.25   0.21   0.63 

``` r
ggplot(data.frame(week = 1:40, alarms), aes(week, alarms)) +
  geom_hline(yintercept = band, linetype = "dashed") +
  geom_vline(xintercept = 25.5, colour = "grey60") +
  geom_point(size = 2.5, colour = "#0f7981") +
  scale_y_continuous(limits = c(0, 0.8),
                     labels = function(y) paste0(100 * y, "%")) +
  labs(x = "Week (simulated)", y = "Patients with an alarm")
```

{{% /lectures/code %}}

## What is new, and what is not

The next brochure will offer more: models trained on text and pictures at once and put to
many tasks, assistants that write the discharge letter, programs that act in several
steps. Some will be very good. The questions do not change. What did it learn from? Does it
work here, for all of our patients? Who will notice when it is wrong? A model that can do
a thousand tasks must be asked a thousand times.

## The folder, once more

"So," says the doctor. "Could a machine do all this?"

It can take over a great deal. It can
[find the patient most like this one](/lectures/artificial-intelligence/mathematics/),
fit a model, try a thousand thresholds, and read a picture before you find your coffee.
It does not tire, and it applies the same rule at four in the morning as at ten.

What it cannot do is decide what the rule is for. Someone has to choose the question, know
where the numbers came from, and notice when they cannot be true. Someone has to say how
much worse a missed case is than a false alarm, whether the patient in the chair resembles
those in the folder, and what to tell them. And someone has to answer for it. That
is the doctor's share, and now partly yours.

"Not this Monday, then," says the doctor. Not this Monday. First we need more women in the
folder.

On [your first morning](/lectures/biostatistics/intro/) the doctor asked what a typical
patient looks like. Since then you have described these patients, compared them, caught a fault in their
records and taught a machine to guess about them. All the chapters are on the
[lectures page](/lectures/).

The folder is still on your desk, and the next patient is not in it.[^6]

[^1]: Obermeyer, Z., Powers, B., Vogeli, C., & Mullainathan, S. (2019).
    Dissecting racial bias in an algorithm used to manage the health of populations.
    *Science*, 366(6464), 447--453. <https://doi.org/10.1126/science.aax2342>

[^2]: Kleinberg, J., Mullainathan, S., & Raghavan, M. (2016). Inherent
    trade-offs in the fair determination of risk scores.
    <https://arxiv.org/abs/1609.05807>

[^3]: Regulation (EU) 2024/1689, Articles 6 and 14.
    <https://eur-lex.europa.eu/eli/reg/2024/1689/oj>

[^4]: Wong, A., Otles, E., Donnelly, J. P., et al. (2021). External validation of a
    widely implemented proprietary sepsis prediction model in hospitalized patients.
    *JAMA Internal Medicine*, 181(8), 1065--1070.
    <https://doi.org/10.1001/jamainternmed.2021.2626>

[^5]: Collins, G. S., Moons, K. G. M., Dhiman, P., et al. (2024). TRIPOD+AI
    statement. *BMJ*, 385, e078378. <https://doi.org/10.1136/bmj-2023-078378>. Liu, X.,
    Cruz Rivera, S., Moher, D., et al. (2020). Reporting guidelines for clinical trial
    reports for interventions involving artificial intelligence: the CONSORT-AI extension.
    *Nature Medicine*, 26, 1364--1374. <https://doi.org/10.1038/s41591-020-1034-x>

[^6]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version, which has its own
    column codes.
