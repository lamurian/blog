---
title: Can We Plug In an AI?
description: >-
  A model is a small box in a long pipe. We change what goes into a simple heart
  model, count the alarms that move, and write down what must stand around it
  before anybody switches it on.
date: 2025-07-12T00:00:00.000Z
weight: 230
tags:
  - digital-health
  - machine-learning
  - implementation
  - r
math: true
params:
  kind: lecture
---


The [last chapter](/lectures/digital-health/learning/) ended with data that
people could learn from, and a question: could a machine? The director now lays
a brochure on the table. "It finds heart disease," says the director. "Right 95
times in 100."

The doctor has been here before: [95 in 100 of
whom](/lectures/artificial-intelligence/evaluation/)? The engineer has a
different worry. "Where will it get the cholesterol from?"

Judging a model belongs to the course on machine learning. Our question starts
where that ends. What must stand around a model before we switch it on?

## A small box in a long pipe

A kitchen scale standing on a slope still shows a number, with the same
confidence as ever.

A **model** is a rule that turns measurements into an answer, such as a risk of
disease. In a running service it sits in the middle of a pipe (<a href="#fig-around" class="quarto-xref">Figure 1</a>).
Values arrive from the record and should be checked. The model has a
**version**, so we know which rule answered. Somebody sees the answer. A **log**
notes each step, and there is a way to work without it.

<figure id="fig-around">
<img src="figures/fig-around-1.svg" alt="A flow from top to bottom: values arrive from the record, a check at the door, the model with its version, a person who sees the answer and decides, and watching afterwards. Beside the check is a box saying no score and why. Beside the person is a box saying switched off, work the old way. Under everything lies the log." loading="lazy">
<figcaption>Figure 1: Our drawing: the model is one box. The others are what a service has to add.</figcaption>
</figure>

## A model to practise on

We need a model we may break. We take the 303 real patients of the heart
file,[^1] collected at one American hospital in the 1980s. One row appears
twice, so there are 302.

We split them as in [the course on machine
learning](/lectures/artificial-intelligence/evaluation/), and fit a **logistic
regression**: it adds up seven measurements, each with a weight, into a risk of
heart disease. From a risk of 50% it raises an alarm.

It learnt from 212 patients. The other 90 were set aside
for testing, and 36 of them are ill. It raises 38
alarms and misses 8 of the ill.

This is far too little for a clinic: few patients, old records, one hospital. It
is enough to watch a pipe leak.

{{% lectures/deeper %}}
The weights, and why one fault is small and another large
<!--slot-->

The model adds on the scale of the **log odds**, the logarithm of the chance of
being ill divided by the chance of being healthy:

$$\log \frac{p}{1 - p} = b_0 + b_1 x_1 + \dots + b_7 x_7$$

A value that arrives changed moves the sum by its weight times the change. A
typical cholesterol here is 241 mg/dL. Reading it 10%
high adds 0.14 to
the log odds. Replacing it by zero takes away
1.4, ten times as
much. A heart rate of zero removes a term with a negative weight, so the risk
shoots up. Cholesterol has a small and uncertain weight in this fit, and it
still matters when the whole of it disappears.

{{% lectures/code %}}

``` r
round(coef(model), 4)
```

    (Intercept)         age         sex    trestbps        chol     thalach 
        -5.1887      0.0285      1.5157      0.0267      0.0057     -0.0236 
          exang     oldpeak 
         1.3174      0.6552 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see the biostatistics course
heart$disease <- factor(heart$target == 0,
                        labels = c("no", "yes"))
heart <- heart[, c("disease", "age", "sex", "trestbps", "chol",
                   "thalach", "exang", "oldpeak")]
set.seed(2020)
test_rows <- sample(nrow(heart), 90)
train <- heart[-test_rows, ]
test <- heart[test_rows, ]

model <- glm(disease ~ ., binomial, train)
ill <- test$disease == "yes"
alarm <- function(patients) {
  predict(model, patients, type = "response") >= 0.5
}
```

{{% lectures/then %}}
The weights, and why one fault is small and another large
{{% /lectures/then %}}
{{% /lectures/code %}}

## We change what comes in

Now for a bad week. **We make these changes ourselves**, to what arrives about
the 90 test patients. Patients and model stay as they were.

- a new analyser reads every cholesterol 10% higher;
- after an update one field arrives empty for everybody, and a helpful program
  fills the gap with zero.

{{% lectures/table %}}
<div class="table-scroll">

| What arrives                     | Alarms | New | Lost |
|:---------------------------------|-------:|----:|-----:|
| As it was                        |     38 |   0 |    0 |
| Cholesterol 10% higher           |     40 |   2 |    0 |
| No cholesterol, filled with 0    |     19 |   0 |   19 |
| No exercise pain, filled with 0  |     27 |   0 |   11 |
| No top heart rate, filled with 0 |     89 |  51 |    0 |

</div>
<!--slot-->
Alarms among the 90 test patients, after changes that we made.
{{% /lectures/table %}}

The loudest fault is the heart rate. With a heart that apparently never beats,
89 of 90 patients set off the alarm, and
somebody will ring before lunch. The quiet ones are worse.

{{% lectures/keynumber %}}
19 of 38
<!--slot-->

alarms vanish when the cholesterol field arrives empty and is filled with zero.
No error message appears.

{{% /lectures/keynumber %}}

The ill who are missed rise from 8 to
19 of 36. A missing answer about pain on exercise
does something similar. Complaints about too few alarms are rare.

<figure id="fig-changes">
<img src="figures/fig-changes-1.svg" alt="Four panels plotting each patient's risk after a change against the risk before, with dashed lines at 50 percent. With cholesterol 10 percent higher the marks hug the diagonal. With no cholesterol or no exercise pain answer many marks fall below it, some crossing into the lower right. With no heart rate nearly all marks jump to the top." loading="lazy">
<figcaption>Figure 2: Each mark is a test patient; the changes are ours. Marks in the lower right lost their alarm, marks in the upper left gained one.</figcaption>
</figure>

The new analyser moves only 2 alarms here (<a href="#fig-changes" class="quarto-xref">Figure 2</a>).
That is luck: this model gives cholesterol little weight. You cannot know which
faults matter until you try.

{{% lectures/deeper %}}
More ways to break it
<!--slot-->

Three more changes of our own.

{{% lectures/table %}}
<div class="table-scroll">

| What arrives             | Alarms | New | Lost |
|:-------------------------|-------:|----:|-----:|
| Blood pressure 10 higher |     43 |   5 |    0 |
| Cholesterol in mmol/L    |     20 |   0 |   18 |
| Men and women swapped    |     29 |  10 |   19 |

</div>
<!--slot-->
Changes we made to the same test patients.
{{% /lectures/table %}}

The last row is what happens when two programs code sex the opposite way round.
The count of alarms moves by
9, yet
29 patients get a different answer. A total
can hide a lot of traffic.

{{% lectures/code %}}

``` r
others <- list(
  "Blood pressure 10 higher" =
    transform(test, trestbps = trestbps + 10),
  "Cholesterol in mmol/L" = transform(test, chol = chol / 38.67),
  "Men and women swapped" = transform(test, sex = 1 - sex))
more <- t(sapply(others, count))
more
```

                             alarms new lost missed
    Blood pressure 10 higher     43   5    0      7
    Cholesterol in mmol/L        20   0   18     18
    Men and women swapped        29  10   19     19

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
changed <- list(
  "As it was" = test,
  "Cholesterol 10% higher" = transform(test, chol = 1.1 * chol),
  "No cholesterol, filled with 0" = transform(test, chol = 0),
  "No exercise pain, filled with 0" = transform(test, exang = 0),
  "No top heart rate, filled with 0" =
    transform(test, thalach = 0))
before <- alarm(test)
count <- function(patients) {
  after <- alarm(patients)
  c(alarms = sum(after), new = sum(after & !before),
    lost = sum(before & !after), missed = sum(!after & ill))
}
counts <- t(sapply(changed, count))
counts
```

                                     alarms new lost missed
    As it was                            38   0    0      8
    Cholesterol 10% higher               40   2    0      8
    No cholesterol, filled with 0        19   0   19     19
    No exercise pain, filled with 0      27   0   11     16
    No top heart rate, filled with 0     89  51    0      0

``` r
library(ggplot2)
risk <- function(d) predict(model, d, type = "response")
short <- c("Cholesterol +10%", "No cholesterol",
           "No exercise pain", "No heart rate")
moved <- do.call(rbind, lapply(1:4, function(i) {
  data.frame(change = short[i], before = risk(test),
             after = risk(changed[[i + 1]]))
}))
moved$change <- factor(moved$change, short)
moved$alarm <- with(moved, ifelse(before < 0.5 & after >= 0.5,
  "gained", ifelse(before >= 0.5 & after < 0.5, "lost", "same")))
half <- function(x) paste0(100 * x, "%")
ggplot(moved, aes(before, after, colour = alarm, shape = alarm)) +
  geom_hline(yintercept = 0.5, linetype = "dashed") +
  geom_vline(xintercept = 0.5, linetype = "dashed") +
  geom_point(size = 1.8) +
  facet_wrap(~change, ncol = 2) +
  scale_colour_manual(values = c(gained = "#8a4b00",
    lost = "#161c26", same = "#0f7981")) +
  scale_shape_manual(values = c(gained = 17, lost = 4, same = 1)) +
  scale_x_continuous(limits = c(0, 1), breaks = c(0, 0.5, 1),
                     labels = half) +
  scale_y_continuous(limits = c(0, 1), breaks = c(0, 0.5, 1),
                     labels = half) +
  labs(x = "Risk before", y = "Risk after", colour = "Alarm",
       shape = "Alarm") +
  theme(panel.spacing.x = unit(1.6, "lines"))
```

{{% lectures/then %}}
More ways to break it
{{% /lectures/then %}}
{{% /lectures/code %}}

## A check at the door

First, a doorkeeper looks at each value before the model does.

{{% lectures/walkthrough id="1" %}}
Which of our faults would a range check stop?
<!--slot-->

1.  We let in cholesterol from 80 to 700, a top heart rate from 40 to 230, and
    for exercise pain only 0 (no) or 1 (yes).

2.  A cholesterol or a heart rate of zero is outside. Patients stopped, for each
    of the two:

    90 and 90 of 90

3.  A zero for exercise pain means "no pain", a proper answer. Patients stopped:

    0

4.  Read 10% high, the largest cholesterol becomes
    459, still inside. Patients stopped:

    0

{{% lectures/result %}}

The check stops two of our four faults. It cannot tell "no" from "not recorded",
or a true value from an inflated one.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
# limits we chose for the example, not clinical advice
limits <- list(trestbps = c(60, 260), chol = c(80, 700),
               thalach = c(40, 230), exang = c(0, 1))
stopped <- function(patients) {
  bad <- mapply(function(x, lim) x < lim[1] | x > lim[2],
                patients[names(limits)], limits)
  sum(rowSums(bad) > 0)
}
door <- sapply(changed, stopped)
door
```

                           As it was           Cholesterol 10% higher 
                                   0                                0 
       No cholesterol, filled with 0  No exercise pain, filled with 0 
                                  90                                0 
    No top heart rate, filled with 0 
                                  90 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

So the first rule is older than computers: an empty box stays empty. Our model,
handed a truly empty value, returns no risk at all. The harm came from the step
that filled it. The screen should then say "no score: exercise pain not
recorded", which a nurse can put right.

{{% lectures/takeaway %}}

A check at the door stops what is impossible. It lets through what is merely
wrong.

{{% /lectures/takeaway %}}

Whatever the door decides goes into the log, so that somebody can tell months
later what the model was given and what became of its answer. Here is a line for a real patient of the file, with the cholesterol emptied
by us; the time and the staff are invented.

<div class="table-scroll">

| The log notes | Example |
|:----------------|:------------------------------------------------------|
| When | Tuesday, 10:14 |
| Which model | Heart risk, version 1 |
| What arrived | Age 68, blood pressure 118, cholesterol empty, and four more |
| What it answered | No score: cholesterol missing |
| Who saw it | Nurse on duty |
| What they did | Asked the laboratory |

</div>

Change a weight, a threshold or the way a gap is filled, and it is a new version.
A log of who saw what needs [rules on who reads
it](/lectures/interoperability/access/).

## Here first, and unseen

A model bought from elsewhere learnt from other people, measured on other
machines. So it gets a **local check**: count its mistakes on your own patients
before anyone relies on it. [External
validation](/lectures/statistics/selection/) is the statistician's name for
testing on patients from elsewhere.

A sepsis model in use at hundreds of American hospitals shows why. Sepsis is a
dangerous reaction of the body to infection. One university health system checked
it on 27,697 adults and their 38,455 hospital stays.[^2] Its **area under the
ROC curve**, the chance that a stay with sepsis gets a higher score than one
without, one of each drawn at random, was 0.63. A coin gets 0.5. The developer's own documents had given
0.76 to 0.83. The model raised no alert for 1,709 of the 2,552 stays with sepsis,
67 in 100.

The check must also be timed like real use. When the authors counted scores given
up to three hours after sepsis had begun, the area rose to 0.80.

Then comes the **silent trial**, which a letter in a medical journal advises for
new settings.[^3] The model runs on today's records, and nobody who
treats patients sees the answers. It finds the empty fields, the odd units and
how often the alarm would ring.

Only then do a few places see it, with named people who are trained and free to
disagree. A guideline called DECIDE-AI lists what a
report of such an early, small trial should tell, among it the version, how
missing data were handled, the errors, and when users disagreed with the model
and why.[^4] It also makes a good list for a log.

Before the start, write the **stop rule**: what you will see, and what you will
then do. "We stop if it seems bad" is a wish.

## Watch what goes in

The truth about each patient arrives late, or never. Alarms and inputs arrive at
once. We **simulate** 24 months at a
clinic that sees 100 patients a month, drawn with repeats from our test patients.
From month 13 we make cholesterol read 10% high.

<figure id="fig-watch">
<img src="figures/fig-watch-1.svg" alt="Two panels over 24 months. In the upper panel the share of patients with an alarm scatters between its two dashed lines before and after month 13, with one later month just above. In the lower panel the median cholesterol stays inside its lines for twelve months and then lies clearly above them every month." loading="lazy">
<figcaption>Figure 3: Simulated months: from month 13 (upright line) we raise cholesterol by 10%. Dashed lines hold the middle 95 of 100 unchanged months.</figcaption>
</figure>
{{% lectures/walkthrough id="2" %}}
Which gives the new analyser away, the alarms or the cholesterol?
<!--slot-->

1.  In 95 of 100 simulated months without the change, the share of patients with an alarm lies in
    this range.

    32% to 52%

2.  The middle cholesterol of a month, the **median**, lies in this one.

    233 to 249 mg/dL

3.  Simulate 2,000 months with the new analyser. Months in 100 with the alarms
    outside their range:

    6

4.  Months in 100 with the median cholesterol outside its range:

    100

{{% lectures/result %}}

The alarms barely notice. The cholesterol itself shows the fault almost at once.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

<a href="#fig-watch" class="quarto-xref">Figure 3</a> shows the same. A [changed unit can move the
alarms](/lectures/artificial-intelligence/practice/), but the inputs tell sooner
and say where. Count empty fields too, and misses once diagnoses are known.

{{% lectures/takeaway %}}

Watch what goes into a model, and not only what comes out.

{{% /lectures/takeaway %}}

The university of the sepsis check also used that model. The same letter reports
that in April 2020 it had to be switched off: the pandemic had changed the
patients, and it was raising false alarms. A committee there could say stop.

So name who may switch ours off. The screen then says
"model off", never an old score or a zero. The clinic works the old way, as in any
[stop of the system](/lectures/digital-health/reliability/). After a bad update,
[go back](/lectures/digital-health/safety/) a version.

{{% lectures/code %}}

``` r
one_month <- function(extra = 1) {
  d <- test[sample(nrow(test), 100, replace = TRUE), ]
  d$chol <- extra * d$chol
  c(alarms = mean(alarm(d)), chol = median(d$chol))
}
set.seed(230)
usual <- replicate(2000, one_month())
band <- apply(usual, 1, quantile, c(0.025, 0.975))
later <- replicate(2000, one_month(extra = 1.1))
outside <- rowMeans(later < band[1, ] | later > band[2, ])
band
```

          alarms chol
    2.5%    0.32  233
    97.5%   0.52  249

``` r
round(outside, 2)
```

    alarms   chol 
      0.06   1.00 

``` r
set.seed(232)
months <- sapply(1:24, function(m) {
  one_month(if (m > 12) 1.1 else 1)
})
what <- c("Patients with an alarm (%)", "Median cholesterol")
shown <- function(m) {
  data.frame(month = rep(seq_len(ncol(m)), each = 2),
             what = factor(what, what),
             value = c(rbind(100 * m[1, ], m[2, ])))
}
lines_at <- shown(t(band))
ggplot(shown(months), aes(month, value)) +
  geom_hline(data = lines_at, aes(yintercept = value),
             linetype = "dashed") +
  geom_vline(xintercept = 12.5, colour = "grey60") +
  geom_point(size = 2, colour = "#0f7981") +
  facet_wrap(~what, ncol = 1, scales = "free_y") +
  scale_x_continuous(breaks = c(1, 6, 12, 18, 24)) +
  labs(x = "Month (simulated)", y = NULL)
```

{{% /lectures/code %}}

## A model that writes sentences

"Ours can write the discharge letter," says the director, turning the page.
A **large language model** writes by having learnt which words tend to follow
which. WHO's guidance of 2024 is about such models, and those that also take
pictures.[^5] Keep three things.

- **Fluent and wrong.** It may list a medicine the patient never took. The
  guidance says such falsehoods, often called hallucinations, look just like
  correct answers.
- **Sent where?** A letter typed into a service on the internet goes to somebody
  else's [computer](/lectures/digital-health/hosting/). The guidance warns that
  it may be kept, used to improve the model, or disclosed.
- **Who checks?** A person, with the record open and time to read. Trusting a
  usually right machine too much is called **automation bias**.

## What the law says

Our province is invented. The European Union has Regulation (EU)
2024/1689, the AI Act, given here as amended in July 2026.[^6] An AI system
is **high-risk** if it is, or is a safety part of, a product such as a medical
device that must be assessed by an outside body (Article 6(1)), or if its use is
on a list, which includes sorting emergency patients (Article 6(2)).

For such a system, people must be able to disregard its answer and to stop it
(Article 14). Whoever uses it must put people with the training and authority in
charge of that, feed it relevant input where they control the input, watch it, suspend
it when it may present a risk, and keep its logs for at least six months
(Article 26). The amendment postponed these duties: they apply from 2 December
2027 for the list and 2 August 2028 for the products (Article 113). Whether your program counts is a question for a lawyer.

{{% lectures/deeper %}}
A little further into the Act
<!--slot-->

The **provider** develops a system or puts it on the market under its own name;
the **deployer** uses it under its own authority. A hospital that builds its own
and uses it may well be both.

Article 6(3) lets some systems on the list count as not high-risk, for instance
when they only do a narrow procedural task. Article 26(11) asks deployers of
listed systems to tell people that such a system is used in decisions about them.
Article 4 asks providers and deployers to help their staff learn enough about the
AI they use. Article 111(2) treats high-risk systems already in service when the
duties begin differently: the Act reaches them once their design changes
significantly, and those meant for public authorities by 2 August 2030.

The rules for [medical devices](/lectures/digital-health/safety/) apply
alongside.

{{% /lectures/deeper %}}

## One page for the model

What we know about a model should fit on one page, its **passport**. Here is
ours.

{{% lectures/table %}}
<div class="table-scroll">

| Question | Our heart model |
|:-----------------------------------|:-----------------------------------|
| What is it for? | Practice. Not for care |
| What did it learn from? | 212 patients, one hospital, 1980s |
| Which version? | 1: seven inputs, no gap filled |
| Where was it checked? | 90 patients of the same hospital, nowhere else |
| When does it alarm? | From a risk of 50%, a line not yet argued for |
| Who watches, and what? | A named person: inputs, empty fields and alarms each month; misses when diagnoses are known |
| When is it switched off? | A monthly middle value leaves its usual range, gaps pile up, or a named clinician says so |

</div>
<!--slot-->
Filled in honestly, a passport shows its weak lines.
{{% /lectures/table %}}

With such a passport our model stays in the drawer, which cost one page to find
out.

So around a model stand a check on what comes in, a version, a log, a person who
can overrule it, a way to work without it, a trial here, somebody watching, and
somebody who may switch it off.

The director puts the brochure away. We have every piece, from the power socket
to the passport. The telephone rings, and it is the ministry again: "So,
on Monday?" The answer is the last chapter,
[The Plan on One Page](/lectures/digital-health/practice/).

[^1]: Janosi A, Steinbrunn W, Pfisterer M, Detrano R (1989). *Heart Disease*
    &#91;dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. CC BY 4.0. A widely shared copy of the
    Cleveland records.

[^2]: Wong A, Otles E, Donnelly JP, et al. (2021). External validation of a
    widely implemented proprietary sepsis prediction model in hospitalized
    patients. *JAMA Internal Medicine*.
    <https://doi.org/10.1001/jamainternmed.2021.2626>

[^3]: Finlayson SG, Subbaswamy A, Singh K, et al. (2021). The clinician
    and dataset shift in artificial intelligence. *New England Journal of
    Medicine*. <https://doi.org/10.1056/NEJMc2104626>. One of the authors chaired
    the hospital committee that switched the model off.

[^4]: Vasey B, Nagendran M, Campbell B, et al. (2022). Reporting guideline
    for the early stage clinical evaluation of decision support systems driven by
    artificial intelligence: DECIDE-AI. *BMJ*.
    <https://doi.org/10.1136/bmj-2022-070904>

[^5]: World Health Organization (2024). *Ethics and governance of artificial
    intelligence for health: guidance on large multi-modal models*.
    <https://www.who.int/publications/i/item/9789240084759>

[^6]: Regulation (EU) 2024/1689 (Artificial Intelligence Act), Articles 3, 4,
    6, 14, 26, 111 and 113, <https://eur-lex.europa.eu/eli/reg/2024/1689/oj/eng>,
    as amended by Regulation (EU) 2026/1744,
    <https://eur-lex.europa.eu/eli/reg/2026/1744/oj/eng>. Checked in December
    2026. The first text had set 2 August 2026 and 2 August 2027.
