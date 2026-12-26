---
title: Who Answers for It?
description: >-
  The model is good, and on Monday it could be switched on. Before that we ask
  whom it fails, whose records it holds, and who will notice when it goes wrong
  without a word. The folder goes back on the shelf with an answer.
date: 2026-12-26T00:00:00.000Z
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

It is a quiet afternoon. The model is our own, the logistic regression that did about as
well as anything else we tried. It tells ill from healthy for about three patients in four. The brochure from
the salesperson has gone to the paper bin. Nothing stands between us and Monday but this
question, so we take the afternoon for it.

## Good on average

"Misses somebody" is a good place to start. *Whom* does it miss?

The 90 patients from the drawer held only a few ill women, too few to say anything. So we
use the whole folder and [cross-validate](/lectures/artificial-intelligence/workflow/). Every
patient is judged by a model that never saw them.

<figure id="fig-groups">
<img src="figures/fig-groups-1.svg" alt="Three points with horizontal error bars. Everybody and men lie near 0.7 with short bars. Women lie at 0.5, with a bar from about 0.3 to 0.7." loading="lazy">
<figcaption>Figure 1: Share of ill patients that the model finds, with exact 95% confidence intervals.</figcaption>
</figure>

It finds 74% of the ill men and
50% of the ill women. For a woman, the machine
is a coin toss (<a href="#fig-groups" class="quarto-xref">Figure 1</a>). The interval is wide, since there are only
24 of them, so the true difference may be smaller, or larger. But look at
the first row. "70% of the ill" is true, sounds fine, and
hides the women completely. **An average describes the group that is largest.**

So report every model by the groups that matter, and settle on those before you look. In our folder we can check sex and
age. We cannot check income, language or skin colour, because nobody wrote them down. A gap you
have not measured is not a gap you do not have.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see the statistics course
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
groups$who <- factor(rownames(groups), rev(rownames(groups)))
ggplot(groups, aes(share, who)) +
  geom_pointrange(aes(xmin = low, xmax = high),
                  colour = "#0f7981") +
  scale_x_continuous(limits = c(0, 1)) +
  labs(x = "Share of the ill who are found (sensitivity)",
       y = NULL)
```

{{% /lectures/code %}}

## How it got that way

Nobody told the machine to neglect women. It learnt it from the pile. Among our women
25% are ill, among our men
55%, so a woman starts with a low risk and
needs strong signs to be believed. And the pile is not the world. It holds people
whom somebody chose to send to a heart clinic. If women were sent later, or for other complaints, the
machine has inherited that decision, and would repeat it with the
calm of a calculator.

The label can carry a habit as well. In the United States a widely used program picked patients
for extra care by predicting who would *cost* the most. Costs are easy to
count, and seemed a fair stand-in for illness. But less money was being spent on Black patients who were
just as ill, so at the same score they were considerably sicker. By the
authors' estimate, putting this right would raise the share of Black patients among those
given extra help from 17.7% to 46.5%.[^1]

Leaving the sensitive column out does not help. Other columns give it away, and without
it you can no longer check.

Could we simply lower the threshold for women?

At 0.3 it finds 19 of the 24, for
12 false alarms instead of 5. That may well be
the right thing to do. But now the same risk leads to different treatment. When a disease is more common in one
group than in the other, an imperfect model cannot be fair in every sense at once: risks that mean the
same in both groups, *and* equal average scores for the ill, *and* for the healthy.
That has been proved.[^2] So someone must say which kind of fairness matters
here, and that is not a calculation.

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

{{% /lectures/code %}}

## Ask it why

We take the ill woman to whom the model gave the lowest risk and ask it to
explain itself, using the version trained on the whole folder, which is the one that would
run on Monday. In a logistic regression that is easy. Each column adds something to the
score or takes something away, compared with an average patient.

<figure id="fig-why">
<img src="figures/fig-why-1.svg" alt="Bars to the left and right of zero for seven measurements. The longest bars, for sex, heart rate, ECG dip and exercise pain, all point to the left, towards healthy. Only age points to the right, and barely." loading="lazy">
<figcaption>Figure 2: What pushed the risk of one missed patient up or down, on the scale of the model (log odds).</figcaption>
</figure>

A risk of 3%, and <a href="#fig-why" class="quarto-xref">Figure 2</a> shows why: she is a
woman, her heart rate went high, her ECG showed no dip and she had no pain on exercise. For the machine everything about her said
healthy, and she was ill. The explanation is perfectly correct. It explains
the *model*. It says nothing about her heart.

For a forest or a deep network such pictures need extra tools, which give an approximation of
what the model does. They are good for catching nonsense, such as a mark in the corner. They are not a
reason to believe.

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
bars <- data.frame(column = names(push), push)
ggplot(bars, aes(push, reorder(column, abs(push)))) +
  geom_col(width = 0.6) +
  geom_vline(xintercept = 0) +
  labs(x = "Towards healthy  |  towards ill", y = NULL)
```

{{% /lectures/code %}}

## Taking off the name is not enough

To run the model elsewhere, or to let others check it, we would have to share the folder. It
holds no names, so surely it is anonymous? Suppose someone knows a few facts about
a neighbour. How many of our patients are the only one who fits?

With age and sex, 5%. Add the blood pressure,
78%. Add cholesterol, and every single patient stands
alone. The columns that make the data useful are the ones that point to a person.

So data travel under rules. Patients should know what their records are used for, and
the law often requires that they agree or can object. One shares as little as will do, with named people, for a
stated purpose. Sometimes the data can stay where they are, and the model travels from hospital to hospital
instead, which is called **federated learning**. And remember that a trained model may
itself give away something about the patients it learnt from.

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

Rules differ between countries and keep changing, so look yours up. The direction is similar,
though. A program that helps to diagnose or treat is usually treated as a medical
device, and has to be shown to be safe before it is sold. The European Union's AI Act of 2024 puts
many of these systems in its high-risk class. Among other things it demands that people can oversee
them, and that they can overrule them.[^3]

A person who *can* overrule must also be *able* to. Give a tired doctor four hundred alarms
a day, and they will click them away. Give them a machine that is right nineteen
times, and they will wave the twentieth through. This is **automation bias**, and "a human
checks it" is no protection against it. Oversight needs time, the reasons behind the
number, and a department head who does not frown at "I disagreed".

So write down, before Monday, who chose the threshold, who acts on an alarm, who may switch the
thing off, and whom the patient can ask. For our clinic the short answer to the doctor
is: you do, for the patient. We do, for the model. And that only works if both of us know
it.

## It takes more than a programmer

Nobody in this story could have done it alone. Look at who caught what.

<div class="table-scroll">

| Who | Knows | In our story |
|:-----------------------|:-----------------------|:-----------------------|
| Doctor, nurse | what can be acted on, and when | which columns exist at the end of the test |
| Patient | what a mistake costs | what a false alarm does to a life |
| Data manager | how a number got into the table | a 4 that means "missing" |
| Statistician | what the numbers can bear | 24 women are few |
| Engineer | how it runs, and how it breaks | what happens on Monday at eight |
| Ethics, law | what is allowed, and owed | who may see the folder |

</div>

The costliest mistakes sit between two chairs. The programmer does not know that the label
is odd, the doctor does not know that it matters, and each supposes the other has checked. Our reversed
diagnosis would have sailed through. So begin together, with the question and not with the model,
and agree on words early: "sensitivity" and "recall" are the same thing, and
"significant" is not the same thing to everyone.

## Read it as if a stranger had sent it

Most models you meet will be somebody else's. One of them, a warning system for sepsis,
was running in hundreds of American hospitals when a university hospital tested it on its own
patients. The area under the ROC curve was 0.63. It missed 67% of the patients with
sepsis, while raising alarms for 18% of all patients.[^4]

So before you use one, or believe a paper about one, ask:

1.  **Question.** Who would do what differently because of it?
2.  **Patients.** Who was in the training data, and do they resemble yours?
3.  **Label.** What exactly was predicted, and who decided on the truth?
4.  **Timing.** Was everything it uses known at the moment of use?
5.  **Drawer.** Were the test patients kept away, from every step?
6.  **Elsewhere.** Was it tested in other places, by other people?
7.  **Numbers.** Sensitivity, specificity *and* calibration, with intervals?
8.  **Groups.** For whom does it do worse?
9.  **Rival.** Is it better than a simple rule, or than what you do now?
10. **Benefit.** Has anyone shown that patients fare better with it?

The last is the hardest and the rarest. A better score is not yet a better outcome, and
only a trial can show the step from one to the other. For authors there are checklists
to the same effect: TRIPOD+AI for papers on prediction models, CONSORT-AI for
trials.[^5] They also serve a reader well.

## Monday, and the Mondays after

Say all is well, and we switch it on. We **simulate** the first forty weeks: each week
fifty patients, drawn from our own folder. In week 26 the laboratory changes its
report. Cholesterol now comes in mmol/L, as in much of the world, and nobody
tells us. The numbers are almost forty times smaller.

<figure id="fig-drift">
<img src="figures/fig-drift-1.svg" alt="Dots for forty weeks. Up to week 25 they scatter around 0.43, between dashed lines at about 0.2 and 0.6, except that week 25 itself lies just above the upper one. From week 26, marked by a vertical line, they drop to around 0.25, and four of them fall below the lower dashed line." loading="lazy">
<figcaption>Figure 3: Simulated: share of patients with an alarm in each week. The dashed lines are the limits of what the first twenty weeks lead us to expect.</figcaption>
</figure>

No error, no message. The machine went on giving neat answers, and from one week
to the next it saw 43 alarms in 100 patients turn into
25. The ill were still coming. In <a href="#fig-drift" class="quarto-xref">Figure 3</a> the drop is plain,
because somebody drew the chart. Checking single weeks against the limits works less
well. Only 4 of the 15 bad weeks fall below the lower line,
and the first to cross any line was week 25, when nothing was wrong.

Units change, devices change, the patients who are sent change, treatments change. This is called
**drift**, and every model has it coming. So keep watching what goes in, what
comes out and, when the diagnosis is known, how often it was right. Retraining is a new
model, and starts again at the top of the list.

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
  geom_point(size = 2.5) +
  scale_y_continuous(limits = c(0, 0.8)) +
  labs(x = "Week", y = "Share with an alarm")
```

{{% /lectures/code %}}

## What is new, and what is not

The next brochure will offer something else. Models trained on everything at once,
pictures, letters and laboratory values, and then adapted to many tasks. Assistants that
write the discharge letter. Programs that carry out several steps by themselves.

Some of it will be very good. The questions do not change. What is it for? What did it learn from? How do
we know that it works, here, for all of our patients? What happens when it is wrong,
and who will notice? If a model can do a thousand tasks, there are a thousand times to
ask.

## The folder, once more

"So," says the doctor. "Could a machine do all this?"

It can take over a great deal. It can
[find the patient most like this one](/lectures/artificial-intelligence/mathematics/),
fit a model, try a thousand thresholds, and read a picture before you find
your coffee. It does not tire, and it applies the same rule at four in the
morning as at ten.

What it cannot do is decide what the rule is for. Someone has to choose the
question, know where the numbers came from, and notice when they cannot be
true. Someone has to say how much worse a missed case is than a false alarm,
whether the patient in the chair resembles the patients in the folder, and what
to tell them. And someone has to answer for it. That is the doctor's share, and
now partly yours.

"Not this Monday, then," says the doctor. Not this Monday. First we need more women in the
folder.

On [your first morning](/lectures/biostatistics/intro/) the doctor asked what a typical
patient looks like. Since then you have described these patients, compared them,
caught a fault in their records and taught a machine to guess about them. All the
chapters are on the [lectures page](/lectures/).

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
