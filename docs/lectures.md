# Writing the lectures

For whoever writes or changes a chapter. Read it through before you start; of the
course outlines and data further down, you need your own course's and the shared
`heart.csv`. The commands are in the README.
`content/lectures/biostatistics/intro/` is the model: read its `index.qmd` and
`slides.yaml`, and look at its page, before writing.

## The reader

Write for a curious adult who knows no R and no statistics, reads on a phone and
opens nothing: every "R code" line and every "Going deeper" box stays closed. The
page has to tell them the whole story by itself.

The second reader is a student who opens everything. The student loses nothing:
whatever a chapter teaches is still there, on the page or folded.

## Two layers

The **main path** is what shows while everything is folded. It has 1,500 to 2,000
words. Walkthroughs (the numbers in their steps too), key numbers, takeaways,
captions and tables count; code, the formulas inside walkthroughs, "Going
deeper" boxes and footnotes do not.
Count on the rendered file:

```sh
awk '/^---$/ && ++m <= 2 { next }  m < 2 { next }
  /^```/ { code = !code; next }
  /^\{\{% \/lectures\/(code|deeper|formula) / { fold--; next }
  /^\{\{% lectures\/(code|deeper|formula) / { fold++; next }
  /^\[\^/ { note = 1; next }  note && /^(    |$)/ { next }  { note = 0 }
  !code && !fold && !/^\{\{/ { gsub(/<[^>]*>|\]\([^)]*\)/, " "); print }
  ' content/lectures/<course>/<chapter>/index.md |
  grep -o '[^ ]*[[:alnum:]][^ ]*' | wc -l
```

The main path keeps:

- the question, the idea, and the answer with its uncertainty;
- the warning that data are simulated or artificial, in the running text where
  they first appear, and not only in a box or a caption;
- the cautions about care and ethics (what may not be said or concluded about
  patients, money or a screening score);
- the misreading that the reader is most likely to fall into.

"Going deeper" takes what a reader can follow the story without: formulas,
derivations, assumption checks, remarks on R and its packages, variants of the
method, comparisons of software output, the sentence for a paper, tables of
symbols. No formula stands on the main path, and no symbol such as x̄ or μ: a
formula that belongs to a calculation goes into the walkthrough's `.formula`, any
other into "Going deeper".

## The story

You are new at a heart clinic. A senior doctor ("the doctor": no name, no gender)
keeps asking questions about the same 303 patients. Each chapter answers one
question and ends on the next. The reader is "you"; writer and reader together
are "we".

A chapter goes: a scene, the question, a first attempt that fails, the idea that
fixes it, what we can now say, the next question. Its question is the line under
`params.parts` in the course's `_index.md`, shown on the course page: the chapter
must answer it.

Each section inside has the same beat, and one new idea:

1. the question we have now;
2. a picture or an analogy, before any name;
3. a worked example with real numbers from our data;
4. what it means for the patient or the clinic;
5. the next question, which leads into the next section.

### Biostatistics

| Weight | Directory | Title | Opens with | Ends with |
|---|---|---|---|---|
| 10 | `intro` | Meet the Patients | "What does a typical patient look like?" | Is a cholesterol of 564 unusual? |
| 20 | `data` | What Counts as Unusual? | The woman at 564: how surprised should we be? | Averages are predictable even when patients are not. The doctor has a claim: high cholesterol is why these people get chest pain when they exercise. Can we show it? |
| 30 | `hypothesis` | Asking a Fair Question | The doctor's claim about cholesterol and chest pain | We have a fair question and a design. How sure must we be, and how many patients do we need? |
| 40 | `power` | How Sure, How Many? | A courtroom: a false alarm or a missed case | Enough planning. The folder has a column called `target`, the diagnosis. Do the sick and the healthy differ? |
| 50 | `independence` | The Label That Lied | Comparing the sick and the healthy by sex and chest pain | The label is repaired. Now compare something measured, not counted: heart rate |
| 60 | `par-meandiff` | Do the Sick Differ? | Highest heart rate in patients with and without disease | Every test here leaned on a bell curve. `oldpeak` does not look like one |
| 70 | `nonpar-meandiff` | When the Bell Curve Breaks | The skewed `oldpeak` | We can tell groups apart. But age is not a group. How does heart rate change with age? |
| 80 | `cor` | Drawing the Line | Age and highest heart rate move together | The doctor wants a yes or no: does this patient have the disease? A line cannot answer that |
| 90 | `glm` | Predicting Yes or No | A straight line predicts a risk of 118% | The doctor wants to publish. Would you believe this study? |
| 100 | `appraisal` | Would You Believe This Study? | You are the reviewer of your own investigation | The end of the course: back to the folder and the first question. The doctor wonders whether a machine could do this |

### Artificial Intelligence

Same clinic, same folder, after the first course. A reader may start here, so
explain what is needed in a sentence and link to the chapter that has the rest.

| Weight | Directory | Title | Opens with | Ends with |
|---|---|---|---|---|
| 10 | `introduction` | Could a Machine Do That? | The doctor compares each patient with earlier ones. Could a machine? | It can settle the numbers of a rule. But before the machine looks, we should |
| 20 | `visualization` | Draw It Honestly | A slide on which cholesterol towers in the sick | A chart holds a few columns. The doctor wants to compare patients on everything |
| 30 | `mathematics` | How a Machine Sees a Patient | "Find me the patient most like this one" | The machine can measure, improve and update a belief. How would we know it learnt anything? |
| 40 | `workflow` | Before the Machine Starts | Training takes a second. What will the score mean? | The plan is signed and 90 patients are in the drawer. Let it try |
| 50 | `algorithms` | Letting the Machine Try | Can a machine learn who is sick? | It gives answers. Are they any good? |
| 60 | `evaluation` | The Model That Was 95% Right | A model that is right 95 times in 100 and helps nobody | A new brochure: this machine reads X-rays |
| 70 | `neural-networks` | Can It Read a Picture? | What does it do that ours cannot? | Suppose it is good, and then it misses somebody |
| 80 | `practice` | Who Answers for It? | "Suppose we switch it on next Monday" | The end of the course: what the machine can and cannot take over from the doctor |

The first three chapters show the whole folder. `workflow` puts 90 patients in a drawer,
`evaluation` opens it, and `algorithms` and `neural-networks` leave it alone. `practice`
cross-validates on everybody.
Pictures are drawn by the chapter's own code. **Say that they are artificial**, in
the text, on the slide and in the caption.

### Data Visualization

The study is written up, and the journal sends
the figures back. Each chapter repairs one figure. The course is about reporting data
so that a reader gets it at once (chapters 1, 2 and 7) and can check it (3 to 6 and 8).
It is for health students and researchers. A reader may start here, as in the course
before. The papers behind each chapter are in
[dataviz-references.md](dataviz-references.md).

By the end you can choose a figure for a question and a reader, show data and
uncertainty without distortion, spot a misleading figure, and hand in one that others
can rebuild.

| Weight | Directory | Title | Opens with | Ends with |
|---|---|---|---|---|
| 10 | `purpose` | What Is This Figure For? | The editor: "We could not tell what your figures say" | We know the message. Why do readers miss it? |
| 20 | `perception` | What the Eye Does First | A correct chart that nobody understands in ten seconds | It reads easily. But it is still a bar with a mean |
| 30 | `distribution` | Nobody Lives in the Bar | A mean `oldpeak` of 0.59 without disease, and 73 of those 164 patients at exactly 0 | The patients are visible. How sure are we of the gap? |
| 40 | `uncertainty` | Which Error Bar? | One gap in heart rate, 158 against 139, and whiskers that nobody named | That was one moment. What happens over time? |
| 50 | `change` | The Average Went Down | Mean cholesterol falls from 285 to 264, and rises in 8 of 60 patients | Every number is right. Can the picture still lie? |
| 60 | `distortion` | True Numbers, False Picture | Cut cholesterol at 280: disease in 59% against 42%. Cut it at 300: 48% against 45% | It is honest for a colleague. What does a patient see? |
| 70 | `audience` | A Figure for the Patient | "So what is my risk?" | They can read it. Can anyone check it? |
| 80 | `reporting` | Show Your Work | The editor asks for the data, the code and the missing patients | The first figure, handed in again, beside the original |

What each one teaches:

- `purpose`: exploring or explaining, one question for a figure, what the author knows
  and the reader does not, graph or table.
- `perception`: how well we judge position, length and area; grouping, sorting and
  labels on the data; clear away, then point.
- `distribution`: dots, histograms, box, violin and raincloud plots, when each of them
  misleads, and what sample size changes.
- `uncertainty`: SD, SE, confidence and prediction interval; saying which one it is;
  drawing the difference itself; dots for possible outcomes.
- `change`: a line for every patient, paired differences, two vertical axes. The
  follow-up is simulated and has no comparison group, so no figure may suggest that
  the programme works.
- `distortion`: axis limits beyond bars, the shape of the plot, bins and cut-offs, the
  best of twenty charts, and the line-up: can you find the real plot among noise?
- `audience`: frequencies and icon arrays, readers who do not read graphs, colour
  maps, alt text, titles that say what the data say. These patients were sent for
  a heart examination, so their share with disease is nobody's risk in the street.
- `reporting`: captions that stand alone; how many, who is left out and why (the row
  that appears twice, the missing `ca` and `thal`, the repaired label); harms; data and
  code; a checklist on one page.

The numbers leave out the row that appears twice, so they count 302 patients. Write them
as inline R all the same.

**Do not repeat, link to it**: the bar cut off at 240, the rounded blood pressures, the
pie chart and the panels for women and men are in `visualization` of the AI course;
Anscombe's four data sets in `cor`; the forest plot in `glm`. Survival curves get a
sentence and a reference, because we have no data on time to an event.

### Health Economics

The figures are printed, and the doctor wants the exercise programme for everybody. The
**director** ("the director": no name, no gender) holds the budget and asks the
questions now. The director is not the villain: every no protects somebody who is not in
the room. A reader may start here.

By the end you can say why health care is not an ordinary market, measure costs and
QALYs, run a within-trial and a model-based evaluation, show their uncertainty, work
out the effect on a budget, and appraise a published study. The papers are in
[health-econ-references.md](health-econ-references.md).

| Weight | Directory | Title | Opens with | Ends with |
|---|---|---|---|---|
| 10 | `scarcity` | Nothing Is Free | "Put everybody on the programme." "And whom do I send home?" | Countries choose too. But what do patients do when care has a price? |
| 20 | `demand` | What a Price Does to a Patient | "Charge a small fee for each session, and we break even" | A price keeps patients away, also those who need care. Then who should pay when somebody falls ill? |
| 30 | `insurance` | Paying for Bad Luck | A patient whose one bad night cost more than a year's wages | Insurance spreads the risk. What about those who are not covered well? |
| 40 | `equity` | Who Pays? | Two households, the same bill | We know who pays. Nobody has yet said what the programme costs |
| 50 | `costs` | What Does It Cost? | "Four dollars a session," says the doctor. The director waits | The average hides something: most patients cost little, a few cost a fortune |
| 60 | `expenditure` | Most Patients Cost Nothing | A mean cost that describes nobody | We can predict costs. What do we get for them? |
| 70 | `outcomes` | How Much Is a Better Year? | "They feel better." "How much better?" | Costs on one side, QALYs on the other. Is it worth it? |
| 80 | `comparison` | Is It Worth It? | Two numbers on a napkin, and what to divide by what | The ratio came from one trial of 302 people. How sure is it? |
| 90 | `trial` | The Trial with a Price Tag | Costs are skewed, answers are missing, and both sides move together | The trial counted costs for a year. The patients will live longer than that |
| 100 | `model` | A Thousand Patients Who Do Not Exist | "What happens in year two? And in year twenty?" | The model needs rates from beyond the trial. Where do they come from? |
| 110 | `survival` | After the Trial Ends | A curve that stops at three years with most patients alive | Every curve was a choice. How wrong could we be? |
| 120 | `uncertainty` | How Wrong Could We Be? | "Two thousand dollars a QALY. Exactly?" | Probably worth it. But the director has to pay this year |
| 130 | `budget` | Worth It, but Can We Pay? | Good value, times every patient who could have it | We can say what it costs and what it buys. Would you believe us? |
| 140 | `appraisal` | Would You Fund It? | The director hands you two reports: a published one and ours | The end of the course: the decision, and the 303 patients of the first folder |

**Whose money.** The base case takes the view of who pays for the care (sessions, visits,
nights in hospital). Paid work lost is added only in the societal view. Say which one.

**Money is US dollars, with its year.** The trial, the unit costs and the model are in
US$ of 2022, MEPS in US$ of 2022, Kenya in US$ of 2013. Rupiah are turned into dollars
at the market rate of the year (2022: Rp 14,850 for a dollar), with the amount in rupiah
once. An amount adjusted for purchasing power is **always written Int$ (PPP)**, never a
plain $, in text, axes, captions and slides, with the year and the factor (2022: Rp 4,919
for an international dollar).

**The answers that all chapters share.** Compute them, never type them; these are here so
that you notice when yours differ.

| What | Value | Chapters |
|---|---|---|
| Trial, first year: extra cost, patients with known costs | US$ 252.50 (253 rounded; the model takes 252) | `costs`, `comparison`, `trial` |
| Trial, first year: extra QALYs, adjusted for the start, complete answers | 0.050 (unadjusted 0.037) | `outcomes`, `comparison`, `trial` |
| Their ratio | about US$ 5,050 per QALY | `comparison`, `trial` |
| Trial: hazard ratio, attack or death; death alone | 0.72 (0.45 to 1.14); 0.74 (0.38 to 1.44) | `survival`, `model` |
| Model, three years of programme, whole life | US$ 602, 0.283 QALYs, US$ 2,128 per QALY | `model`, `uncertainty`, `budget`, `appraisal` |
| Thresholds for Indonesia, per QALY | 1 GDP a head: US$ 4,731 (2022). 14% to 51% of it, by Woods and others: US$ 662 to 2,413 | `comparison` and later |

So the first year alone is poor value and the whole life may be good value, near the top
of one range and well under the other threshold. The Indonesian guideline of 2022 calls up
to 1 GDP a head very cost-effective, and 1 to 3 cost-effective. That tension carries the
course. The mean of 2,000 probabilistic draws is US$ 2,259 per QALY. The model lets fewer
patients die in three years (6.7%) than the trial (13.5%): `model`, `survival` and
`appraisal` say so, as an example of a failed check. Never
write that the programme "is cost-effective" without the threshold.

### Statistics in Psychology

The same clinic, one more colleague. The doctor, the director and "you" are joined by
**the psychologist** ("the psychologist": no name, no gender). The doctor thinks in
arteries, the director in budgets, the psychologist in what people feel and how badly we
measure it; each is sometimes right. A reader may start here.

It opens on a fact in the folder: of the 164 patients without heart disease, 125 still
reported chest pain, 16 of them typical angina. That is a question, not a diagnosis:
**never say that these patients had anxiety or panic.** `heart.csv` holds no psychological
measure at all.

**Practical, not theoretical.** Theory and derivations belong to a later course on
statistics. A chapter goes: question, picture, the result read line by line in
plain words, the common misreading. The sentence for a paper goes into a "Going
deeper" box. A formula appears only where it helps to read a result, and folded.
**No section with derivations at the end.** The analogy or the picture comes
before the name of the method.

By the end you can score and clean a questionnaire, judge its reliability and structure,
compare groups fairly, model repeated and nested data, follow an effect through a step in
between, pool studies, and report all of it. The papers are in
[stats-in-psych-references.md](stats-in-psych-references.md).

| Weight | Directory | Title | Opens with | Ends with |
|---|---|---|---|---|
| 10 | `constructs` | You Cannot Weigh Sadness | Pain without disease. "What else could it be?" "Ask them," says the psychologist. "In numbers," says the doctor | We have a score. The counselled patients end about three points lower. Is that a lot? |
| 20 | `effect` | How Big Is a Point? | "Three points better. Is that a lot?" | We can say how big. But patients answered many times, in two groups |
| 30 | `anova` | Two Groups, Many Visits | Did the counselled patients improve more than the others? | On average yes. Does the same stress weigh the same on everyone? |
| 40 | `regression` | It Depends on Whom You Ask | "Stress makes people depressed." "All people equally?" | We averaged answers such as "several days". May we? |
| 50 | `ordinal` | How Far Is "Often" from "Always"? | The doctor adds up words | The answers are in order. Would the same person give them again tomorrow? |
| 60 | `reliability` | Ask Again Tomorrow | Two scores of one patient, a week apart, differ by four points | The scale is steady. But is it one thing that it measures? |
| 70 | `efa` | How Many Things Are We Asking? | 23 questions on one sheet: one distress, or several? | We found a structure by looking. Anyone can find one by looking |
| 80 | `cfa` | Now Commit to It | "Write it down before you see the new patients" | It holds in students. The clinic treats heart patients |
| 90 | `invariance` | The Same Question, Another Person | Heart patients score higher. More depressed, or another ruler? | The ruler holds overall. One question looks odd: being tired |
| 100 | `irt` | Is a Tired Heart a Sad Heart? | "Of course they are tired," says the doctor | We trust the ruler. Now look at the trial again: patients belong to therapists |
| 110 | `mixed` | Patients Belong to Therapists | "Was it the therapy, or was it the therapist?" | Those who stayed got better. Who comes back at all? |
| 120 | `glmer` | Who Comes Back Next Week? | An empty chair at three o'clock | We know who comes and that it helps. How does it help? |
| 130 | `path` | What Carries the Effect? | "It works." "Through what?" | One arrow at a time. And every arrow carries measurement error |
| 140 | `sem` | Arrows Between Things Unseen | Stress, sleep, anxiety and mood on one napkin | Our model fits our people. What did everyone else find? |
| 150 | `meta` | One Study Is an Anecdote | The director has 167 trials and one afternoon | The literature agrees on average, differs widely, and hints that small trials report more. And ours? |
| 160 | `replication` | Would It Happen Again? | The psychologist asks you to attack your own result | The end of the course: the 125 patients with pain, and what the team may say to them |

What each one teaches, and with which data:

- `constructs` (`heart`, `mind`): a construct, an item, a Likert answer, a sum score, its
  bands and what they are not (a diagnosis); reversed items; careless answers. **It finds
  and proves that the stress items are already reversed** (see the data below), and builds
  the shared cleaning step. Who answered: students, not our patients.
- `effect` (`therapy`, `nhanes`): points against standard deviations, d and g, r, overlap,
  the smallest change that matters, equivalence test with two one-sided tests, by hand in
  base R; "not significant" against "equivalent". Introduce the trial.
- `anova` (`therapy`, weeks 0, 6, 12): mixed factorial ANOVA (between by within), the
  interaction as the answer, planned contrasts, simple effects, ANCOVA on the last score
  against change scores, partial and generalised eta squared, what `aov` does with people
  who left.
- `regression` (`mind`): hierarchical regression and the change in R squared, standardised
  coefficients, centring, moderation with stress by insomnia, simple slopes and their
  picture, collinearity, a control that creates bias (collider), drawn with a small
  simulation. A cross-section cannot say what causes what.
- `ordinal` (`nhanes` or `mind`): one item as an outcome; proportional odds with
  `MASS::polr`, reading the odds ratio and turning it into probabilities, checking the
  proportional odds, when a t-test on the same answers misleads and when it does not.
- `reliability` (`mind`, `therapy`, `diagnoses`): alpha and what it is not, omega, ICC of
  `phq_screen` and `phq` at week 0, kappa of the raters (two raters, then Fleiss; the
  `irr` package is not here, compute it), standard error of measurement, reliable change
  and clinically significant change for each patient, validity in words and correlations.
- `efa` (`mind`, the half `explore`): EFA against PCA (link to the AI course), scree,
  parallel analysis and why its answer is advice, oblique rotation, reading loadings and
  cross-loadings, polychoric correlations in a sentence and a check.
- `cfa` (`mind`, the half `confirm`): one factor against three, loadings, fit indices and
  why cut-offs are not laws, residuals and modification indices as temptation, ordinal
  items with WLSMV, a second-order or bifactor model shortly.
- `invariance` (`nhanes`): configural, metric, scalar; the change in CFI; partial
  invariance; comparing latent means; what may be compared at which step.
- `irt` (`nhanes`): from a yes or no item (score 0 against more; say what that loses) with
  Rasch and 2PL to the graded response model with `mirt`; item curves, information, where
  the PHQ-9 measures well; differential item functioning of `phq4`.
- `mixed` (`therapy`, then `beatblues`): why ordinary regression is too sure; random
  intercepts and slopes, ICC, shrinkage in a picture, arm by week, therapists, checking a
  model, a singular or non-converging fit; dropout and what the model assumes about it.
- `glmer` (`therapy`, then `words`): attendance as a logistic mixed model, odds for one
  person against the average over people, therapist and patient effects; then crossed
  effects: persons and words are both samples; maximal against parsimonious models.
- `path` (`therapy`): drawing the diagram, path analysis with `lavaan`, direct, indirect
  and total effect, bootstrap interval, why a product; the hidden cause of both steps
  (`hope` in `therapy.R`), a sensitivity check, and why a cross-section is worse.
- `sem` (`mind`, then `therapy`): measurement model first, then the structure; what
  measurement error does to a path model of the same sums; equivalent models with arrows
  turned round and the same fit; a latent growth curve and its likeness to `mixed`.
- `meta` (`insomnia`): random effects, forest plot (link to `glm` for the plot itself),
  tau, I squared, prediction interval, moderator (the control group), several rows from
  one study, funnel plot, small-study effects, what a low-quality pile adds up to.
- `replication` (`therapy`, and earlier results): forking paths and a small multiverse of
  our own trial, exploratory against confirmatory, preregistration, power by simulation
  for the mixed model, a checklist for reporting (JARS). Pointers in a sentence each to
  Bayesian models, network models and latent class analysis. It closes the course.

**Do not repeat, link to it** (in `/lectures/biostatistics/` unless named): t-tests, Welch,
one-way ANOVA, Tukey, a first two-way ANOVA, sphericity and Cohen's d in `par-meandiff`;
rank tests in `nonpar-meandiff`; correlation and simple regression in `cor`; logistic and
Poisson regression, odds ratios and AIC in `glm`; p-values, intervals and power in `power`;
confounding, design and multiplicity in `hypothesis` and `appraisal`; the odds ratio and
McNemar in `independence`; PCA in `algorithms` of the AI course; multiple imputation in
`trial` of the health economics course; plots of paired data in `change` of the
visualization course. A sentence and a link, then go on.

**The numbers that chapters share.** Compute them, never type them; these are here so that
you notice when yours differ.

| What | Value | Chapters |
|---|---|---|
| `mind` after the shared cleaning | 3,188 of 4,000 | all with `mind` |
| Mean (SD): PHQ-9, GAD-7, ISI, stress | 3.4 (3.6), 2.0 (2.9), 2.9 (3.4), 18.4 (8.2) | same |
| Alpha: PHQ-9, GAD-7, ISI, stress | 0.86, 0.89, 0.86, 0.85 | `reliability` |
| Correlation of PHQ-9 with GAD-7, ISI, stress | 0.76, 0.64, 0.65 | `regression`, `efa` |
| Parallel analysis of the 23 items in `explore` | suggests 5; three can be named | `efa`, `cfa` |
| Three factors in `confirm`, MLR, robust | CFI 0.912, RMSEA 0.065, SRMR 0.048; one factor: CFI 0.787 | `cfa`, `sem` |
| The same, with `phq3` (sleep) on insomnia too | CFI 0.931, RMSEA 0.058 | `cfa`, `sem` |
| The rival from `explore` (PHQ-9 items 6 to 9 on anxiety, `phq3` on insomnia) | CFI 0.930: as good. `sem` says so | `cfa`, `sem` |
| PHQ-9 in `nhanes`, one factor, two groups: configural, metric, scalar | CFI 0.943, 0.942, 0.938 | `invariance` |
| DIF in `nhanes`: `phq4`, tired | clear (chi-squared 31 on 4); no other item | `irt`, `invariance` |
| Trial, week 12: counselling against calls, given the score at week 0 | -2.75 points (-3.61 to -1.89), 232 of 302 patients | `effect`, `anova`, `path`, `replication` |
| Trial, mixed model: extra change a week | -0.24 points | `mixed`, `sem` |
| Trial, through avoidance / directly | -1.47 / -1.30 | `path` |
| CBT for insomnia, one row a study, REML, Knapp-Hartung | g 0.87 (0.79 to 0.96), prediction -0.03 to 1.78, 167 studies | `meta` |

The size of `phq4`'s odd behaviour matters more than its p-value: show what it does to the
total score. In `invariance` it adds 0.15 of the 1.67 points between the groups, in `irt` 0.11 (0.06 to
0.16), or about a third of the gap on the tired question itself. It is much
weaker with two factors or with ordered answers. It depends on the model: say so.

**Stress by insomnia depends on the scale.** In points the slope of stress on the PHQ-9 is
steeper with more insomnia; on a logarithm or a ratio it is flatter, and with curved terms
the interaction mostly goes. No chapter may say that poor sleep "amplifies" stress.

**The change in the trial is not straight.** Counselled patients improve faster in the first
six weeks. The gap at week 12 is -2.87 with straight lines and everybody, -2.61 with a mean
for each week, -2.75 with ANCOVA. In `beatblues` the answer hangs on the covariates: p is
0.17 with `drug` and `episode`, 0.048 without. Never give one without the other.

**The good match of the mediation is luck.** The indirect effect of -1.47 is close to the true
1.5 because two mistakes nearly cancel: the hidden cause makes it too large, the error in
`avoid` too small. The floor of the PHQ-9 at 0 also trims the true 1.5 and 1.2 to about 1.43
and 1.13. Do not use -1.47 as proof that the method works.

**Small trials with big effects are only a hint.** In `insomnia` the usual Egger test gives p =
0.004, but the standard error of g contains g. With one from the group sizes p is 0.53.

**Exploration did not find the three questionnaires.** With three factors in `explore`,
PHQ-9 items 6 to 9 lean on anxiety, low mood rests on items 1, 2 and 4, and `phq3` sits with
insomnia (0.60). Three was a judgement. So the model of three questionnaires in `cfa` and
`sem` is a theory from how the sheets were made, not a finding of `efa`. In `psych`,
`fa.parallel` gives the same answer twice only after `options(mc.cores = 1)`.

**Adding up items does not cure ordered answers.** `ordinal` shows by simulation that sums
of nine still differ when only the spreads differ and the answers crowd at the floor. Say
that a sum serves for groups with similar spreads, not that nine items settle the matter.

**Care.** Item 9 of the PHQ-9 asks about thoughts of being better off dead or of hurting
oneself. Name it plainly, never use it for a joke or a surprise, and say once, where a
chapter shows single answers, that in a real clinic an answer above 0 is followed up by a
person the same day. No jokes about the people who answered. "Depression score", not "the
depressed". A score is a screening result, not a diagnosis.

### Names and order

- Name a directory for its topic, in lower case, without a number or the name of an
  institution. It becomes the address.
- A course's `_index.md` sets the order of its chapters. `params.parts` groups them
  under titles and names every chapter once, with its directory and the question
  it answers; the build stops if one is missing or listed twice. A new chapter
  must be added there. Its title comes from its own front matter.
- Give a chapter a `weight` in the same order, in steps of 10. Courses are ordered
  by their `weight`.
- A new course also needs `subtitle` (and `coverNote` if its picture shows
  simulated data) in its `params`, and a cover: add it to `illustrations/covers.R`
  and run `mise run covers`. The introductions of `/lectures/` and of the course
  state how many courses and chapters there are: keep them right.
- Renaming a directory? Change its `dir` in `params.parts`, add its old address to
  `aliases`, and that address with `slide/` behind it.
- Prefer a link with the title of a chapter to "chapter 5". A number in the text is
  its place in the course, and only means something within that course.

## The data

Shared files, in `content/lectures/data/`. A chapter reads them as
`../../data/<file>`.

`heart.csv`: 303 real patients, UCI Heart Disease, Cleveland Clinic, collected in
the 1980s, CC BY 4.0, <https://doi.org/10.24432/C52P4X>. This is a widely shared
copy whose codes differ from the original.

| Column | Meaning |
|---|---|
| `age`, `sex` | years; 1 male, 0 female |
| `cp` | chest pain: 0 asymptomatic, 1 atypical angina, 2 non-anginal pain, 3 typical angina |
| `trestbps`, `chol` | resting blood pressure in mm Hg; cholesterol in mg/dL |
| `fbs` | fasting blood sugar above 120 mg/dL: 1 yes, 0 no |
| `restecg` | resting ECG: 1 normal, 2 ST-T abnormality, 0 probable left ventricular hypertrophy |
| `thalach` | highest heart rate reached in an exercise test |
| `exang` | chest pain (angina) brought on by exercise: 1 yes, 0 no |
| `oldpeak` | ST depression in the ECG caused by exercise, in mm; 0 or more, skewed |
| `slope` | slope of the ST segment at peak exercise: 0 down, 1 flat, 2 up |
| `ca` | major vessels coloured by fluoroscopy, 0 to 3; **4 means missing** (5 patients) |
| `thal` | 1 fixed defect, 2 normal, 3 reversible defect; **0 means missing** (2 patients) |
| `target` | **reversed**: 1 is *no* heart disease, 0 is heart disease, in all 303 rows |

One row appears twice (302 different rows). It stands where the original has another
patient, a woman of 60 with disease, who is missing from this copy.

The reversed `target` is the turn of the story, in chapter 5. **Chapters 2, 3 and 4
do not use, plot or explain it**; for an outcome they use `exang`. Chapter 5 finds
the fault and proves it. Every later chapter, in every course, starts from the
repaired label, in these words:

```r
# the label is reversed, see chapter 5
heart$disease <- heart$target == 0
```

`cleveland.csv`: the original UCI file (`processed.cleveland.data`) with a header.
`num` is the diagnosis: 0 none, 1 to 4 disease. The same patients but for that one, in another order.
Rows match on `age`, `sex`, `trestbps`, `chol`, `thalach` and `oldpeak`.

`followup.csv`: a **simulated** follow-up of 60 of these patients, made by
`followup.R`, for repeated measurements and counts. **Say that it is simulated at
its first use in every chapter, in the text and on a slide**, and in the caption of every figure drawn from it. Columns:
`patient` (row in `heart.csv`), `age`, `sex`, `sessions` (weekly exercise
sessions offered, 1 to 3), `chol_0`, `chol_3`, `chol_6` (month 0, 3, 6),
`breath_0`, `breath_3`, `breath_6` (breathlessness, 0 none to 4 severe),
`angina_0`, `angina_6` (chest pain in exercise), `visits` (unplanned visits in the
year). There is no comparison group, so it can never show that the programme works.

The chapters from `workflow` to `neural-networks` share one split, so that their results agree:

```r
heart <- unique(read.csv("../../data/heart.csv"))
heart$disease <- factor(heart$target == 0, labels = c("no", "yes")) # the label is reversed
heart <- heart[, c("disease", "age", "sex", "trestbps", "chol", "thalach", "exang", "oldpeak")]
set.seed(2020)
test_rows <- sample(nrow(heart), 90)
train <- heart[-test_rows, ]
test <- heart[test_rows, ]
```

### Data of the health economics course

`health-econ.R` downloads the real files; `trial.R` makes the simulated one. Raw data that
we may not pass on (the RAND experiment, the Vietnamese household survey) are not here.
RAND's published averages are cited from the paper instead.

`trial.csv`: a **simulated** trial of the 302 different patients, exercise programme or
usual care. **Say that it is simulated at its first use in every chapter, in the text and
on a slide, and in the caption of every figure drawn from it.** Only `patient`, `age`,
`sex` and `disease` are real. It says nothing about whether exercise works.

| Column | Meaning |
|---|---|
| `arm` | `programme` or `usual` |
| `eq_0`, `eq_6`, `eq_12` | EQ-5D-5L answers at 0, 6 and 12 months, five digits: mobility, self-care, usual activities, pain or discomfort, anxiety or depression; 1 no problems to 5 extreme. Empty: missing, or dead |
| `sessions`, `visits`, `nights`, `days_lost` | in the first year: supervised sessions, unplanned visits, nights in hospital, days of paid work lost |
| `event_month`, `event` | months until the first heart attack or death; 1 if it happened, 0 if follow-up ended first |
| `death_month`, `died` | the same for death |

Every chapter reads it, and turns it into QALYs and costs, in these words:

```r
trial <- read.csv("../../data/trial.csv", na.strings = "",
  colClasses = c(eq_0 = "character", eq_6 = "character",
                 eq_12 = "character")) # simulated
values <- read.csv("../../data/eq5d.csv")
utility <- function(answers) {
  loss <- sapply(1:5, function(d) {
    level <- as.integer(substr(answers, d, d))
    values$loss[5 * (d - 1) + level]
  })
  1 - rowSums(loss)
}
trial$u_0 <- utility(trial$eq_0)
trial$u_6 <- utility(trial$eq_6)
trial$u_12 <- utility(trial$eq_12)
# from death on, the utility is 0
trial$u_6[trial$died == 1 & trial$death_month < 6] <- 0
trial$u_12[trial$died == 1 & trial$death_month < 12] <- 0
trial$qaly <- with(trial, (u_0 + 2 * u_6 + u_12) / 4)
trial$cost <- with(trial, 4 * sessions + 15 * visits + 60 * nights)
```

| File | Is |
|---|---|
| `eq5d.csv` | what each answer takes off full health in Indonesia: `dimension`, `level`, `loss`. Purba and others (2017), hybrid model, CC BY-NC |
| `unit-costs.csv` | `item`, `unit`, `usd`, `source`. `tariff`: Indonesian hospital tariffs from Dewi and others (2024), CC BY, turned into dollars. `illustrative`: **invented by us; say so** |
| `model.R`, `model-inputs.csv` | the Markov model and its inputs: `run_model()`, `compare()`, `draw_inputs()`. The chapter `model` builds it in full; later ones load it with `source("../../data/model.R", chdir = TRUE)`, show the call and link there. `source` in the inputs says which are `assumed` |
| `lifetable.csv` | death rates per person-year in Indonesia in 2019: `sex` (both, female, male), `age` (start of the group), `m`. World Health Organization |
| `spending.csv` | 2010 to 2023, one row per country and year: `health_usd`, `health_ppp` (Int$), `health_gdp` (%), `oop` (% paid out of pocket), `gdp_usd`, `gdp_ppp` (Int$), `rate` (currency per US$), `ppp` (currency per Int$), `cpi` (2010 = 100), `life`; also `region`, `income`. World Bank, CC BY 4.0 |
| `meps.csv` | 2022, people in US households: `age`, `sex`, `insurance` (private, public, none), `poverty` (1 poor to 5 high income), `health` (1 excellent to 5 poor), `heart` (told of coronary heart disease; adults), `spending`, `paid` (by the family), `visits`, `admissions`, `weight`. Medical Expenditure Panel Survey HC-243, Agency for Healthcare Research and Quality. For statistics only: never try to find out who somebody is |
| `kenya.csv` | 2013, **households that sought care, not all households**, amounts for a year: `urban`, `insured`, `chronic`, `adults` (size in equivalent adults), `food`, `total` (all spending, health included), `health` (paid out of pocket), `weight`. Njagi and others, CC0, <https://doi.org/10.34894/XSS05Q>. **A few households have impossible amounts of millions**; find them, say what you did |
| `statin-model.csv` | the printed inputs of Dewi and others (2024), rupiah, CC BY: `name` (`RA_MI`: from resolved to heart attack), `age` where it depends on it, `value`, `se`. Only for `appraisal` |

### Data of the psychology course

`psychology.R` makes the real files from open sources; `therapy.R` makes the simulated one.
**Three groups of people, never mixed up:** the clinic's patients (`heart`, and simulated
in `therapy`), students (`mind`), and adults in the United States (`nhanes`). Say in every
chapter whose answers it uses.

`therapy.csv`: a **simulated** trial of the 302 different patients: counselling, or
friendly phone calls. **Say that it is simulated at its first use in every chapter, in the
text and on a slide, and in the caption of every figure drawn from it.** Only `patient`,
`age`, `sex` and `disease` are real. It says nothing about whether counselling works. One
row per patient and week, 0 to 12.

| Column | Meaning |
|---|---|
| `patient`, `age`, `sex`, `disease` | as in `heart.csv` (`sex` 1 male; `disease` 1 yes, repaired label) |
| `therapist` | 1 to 16; each sees patients of both arms |
| `arm` | `counselling` or `calls` |
| `travel` | minutes to the clinic, one way |
| `phq_screen`, `stress`, `insomnia` | before the trial: PHQ-9 one week before week 0; PSS-14; ISI |
| `week` | 0 to 12 |
| `attended` | 1 if the patient came to that week's session or took the call; empty in week 0 and after leaving |
| `phq` | PHQ-9 total that week, 0 to 27; empty after leaving |
| `avoid` | weeks 0, 6 and 12: avoiding activity for fear of the heart, 0 to 40. **An invented scale: say so** |

The truth behind it is written in `therapy.R`: 2.7 points at week 12, of which 1.5 through
avoidance; a hidden cause of both steps; leaving depends on the last score and on travel. A
chapter may open that script at its end, as `glm` does with `followup.R`.

`mind.csv`: 4,000 of 24,292 students who answered online in 2021, untidied. Su (2023),
CC BY 4.0, <https://doi.org/10.5281/zenodo.10423537>. Say "students"; describe them further
only from the paper of the dataset.

| Column | Meaning |
|---|---|
| `person`, `sex`, `age` | **ages from 1 to 99: some are impossible** |
| `phq1` to `phq9` | PHQ-9, depression, last two weeks, 0 not at all to 3 nearly every day: little interest, feeling down, sleep, tired, appetite, feeling a failure, concentration, slow or restless, better off dead or self-harm |
| `gad1` to `gad7` | GAD-7, anxiety, same answers: nervous, cannot stop worrying, worrying too much, trouble relaxing, restless, irritable, afraid |
| `isi1` to `isi7` | Insomnia Severity Index, 0 to 4: falling asleep, staying asleep, waking early, dissatisfied, interferes, noticeable, worried |
| `pss1` to `pss14` | Perceived Stress Scale, 14 items, stored as 1 never to 5 very often |
| `phq_sec`, `gad_sec`, `isi_sec`, `pss_sec` | median seconds for one question |

**The trap in `mind.csv`.** Seven stress items are worded positively (4, 5, 6, 7, 9, 10,
13, such as feeling confident) and must be reversed before adding. The file does not say
so, but **they are already reversed**: a high stored value always means more stress. The proof
is in the answers: among people who took their time, the two kinds of item rise together
and rise with the PHQ-9. Among people faster than a second a question the two kinds go in
opposite directions, because they pressed the same button for every sentence. Reverse them
again and stress no longer correlates with anything. `constructs` shows this. Every later
chapter cleans in these words:

```r
mind <- read.csv("../../data/mind.csv")
# seven stress items are stored reversed, see "You Cannot Weigh Sadness"
pressed <- mind[paste0("pss", 1:14)]
turned <- c(4, 5, 6, 7, 9, 10, 13)
pressed[turned] <- 6 - pressed[turned]
same_button <- apply(pressed, 1, function(x) length(unique(x)) == 1)
too_fast <- mind$phq_sec < 1 | mind$pss_sec < 1
mind <- mind[mind$age >= 18 & mind$age <= 60 &
               !same_button & !too_fast, ]
mind$phq <- rowSums(mind[paste0("phq", 1:9)])
mind$gad <- rowSums(mind[paste0("gad", 1:7)])
mind$isi <- rowSums(mind[paste0("isi", 1:7)])
mind$stress <- rowSums(mind[paste0("pss", 1:14)]) - 14 # 0 to 56
```

**Item 12 of the stress scale stands apart**: it asks about thinking of things one has to
accomplish, and does not go with the other 13 (-0.08 after cleaning). It stays in the sum,
as published.

`efa` looks at one half and `cfa` and `sem` test on the other:

```r
set.seed(2020)
half <- sample(nrow(mind), floor(nrow(mind) / 2))
explore <- mind[half, ]
confirm <- mind[-half, ]
```

In `sem`, stress is measured by the items worded negatively that behave: `pss1`, `pss2`,
`pss3`, `pss8`, `pss11`, `pss14`; the chapter says why.

| File | Is |
|---|---|
| `nhanes.csv` | 5,054 US adults, 2005 to 2018 and 2021 to 2023: `person`, `cycle`, `age` (80 means 80 or older), `sex`, `heart` (1: ever told of coronary heart disease or a heart attack), `phq1` to `phq9` as above, asked by an interviewer. All 2,527 with a heart condition and as many others **matched on sex and age**, so it is no picture of the population: no prevalence from it. National Center for Health Statistics, US government data. For statistics only: never try to find out who somebody is |
| `insomnia.csv` | severity of insomnia after treatment: `study`, `year`, `therapy` (`cbt`, `bt` behavioural, `ct` cognitive or third wave, `re` relaxation), `control` (`wl` waiting list, `nt` nothing, `plb` placebo or attention, `pe` education), `instrument`, `format`, `rob` (risk of bias), `n_therapy`, `n_control`, `g` (positive: therapy better), `se`. Some studies have several rows. Metapsy, `insomnia-psyctr` 26.0.0, <https://doi.org/10.5281/zenodo.23977512>, Open Data Commons Attribution License. **A few values of `g` are extreme** (from -1.6 to 4.8); find them, say what you did |
| `beatblues.csv` | 100 patients of a **real** trial of a computerised CBT program: `patient`, `drug`, `episode`, `treatment` (`program`, `usual`), `bdi_0`, `bdi_2`, `bdi_3`, `bdi_5`, `bdi_8` (Beck Depression Inventory at that month; 48 are missing at 8). Proudfoot and others (2003), from the R package HSAUR3, GPL-2 |
| `words.csv` | 25 people decide whether 600 strings are words: `person`, `item`, `stimulus` (word, nonword), `frequency`, `density` (how many look-alikes), `length` in letters, `rt` in seconds, `correct`. Freeman and others (2010), from the R package afex, GPL |
| `diagnoses.csv` | 30 patients, `rater1` to `rater6`: Depression, Personality Disorder, Schizophrenia, Neurosis, Other. Fleiss (1971), from the R package irr, GPL. The raters differ from patient to patient, and the labels are those of 1971 |

## Text

- Short paragraphs, plain words, short sentences. Dry humour is welcome,
  exclamation marks are not. No dashes as punctuation, no "Example, please?", no
  lists of definitions.
- Headings say what happens ("The average lies"), at level `##`.
- The idea comes first, then its name, in bold, with a plain explanation. A term
  from an earlier chapter is explained again in a few words, with a link, since a
  reader may start anywhere. Keep one name for one thing.
- Column names, functions, packages and codes stay in the code. Write
  "cholesterol", not `chol`, and "atypical angina", not "code 1". This holds for
  table headers, axes, legends, captions and alt text too.
- Never refer to a printout or to code: nothing like "the output shows", "in the
  second column" or "we ask `R`".
- Numbers carry their unit and are rounded as a person would say them.
- Rewriting a chapter? Keep its title, address, story, data and results, and keep
  covering what it covers, unless that is wrong. Make the `description` in its
  front matter plain too: search results and tag pages show it.
- Dramatise the clinic, never the patients: invent no facts about real people.
- State history, medicine or literature only when certain of it. Cite no source
  you have not checked, and cite research in a footnote with its DOI. No pictures
  or videos from other sites.
- Link to another chapter as `/lectures/<course>/<directory>/`, and end with the
  link to the next one. The page adds "Chapter 3 of 10" and the cards to the
  previous and next chapter by itself.

## Statistics

- A p-value is the probability of data at least this extreme *if the null
  hypothesis is true*. It is never the probability that a hypothesis is true.
  Never give one bare: "if there were no difference at all, a gap this large
  would turn up in about 3 studies in 100 (p = 0.03)".
- We fail to reject a null hypothesis; we never accept or prove it.
- Report an effect with its confidence interval, not a p-value alone, and say
  what the interval is: "plausible values run from A to B (a 95% confidence
  interval)".
- Not significant is not "no difference". A significant association is not a cause.
- State what a test assumes, and check it, before using it. On the main path, one
  sentence says what the test takes for granted; the check goes into "Going
  deeper". An assumption that fails and changes the answer is part of the story.

## Components

Quarto computes, Hugo designs. In `index.qmd` you write Markdown, chunks and
fenced divs (`:::`), never HTML or shortcodes. The looks are in
`layouts/_partials/lectures/`.

| Written as | Reader sees | How many in a chapter |
|---|---|---|
| any chunk that shows code | nothing in place: see "Where the code goes" | one "R code" line a section |
| `fig-` chunk, `kable()` | a figure or a table with a caption, on the page | where they help |
| `.walkthrough` | "Work it out": numbered steps and a result, always open | up to three, never more than four |
| `.keynumber` | one large number and its meaning | one, at most two |
| `.takeaway` | one highlighted sentence | one, at most two, for the main ideas |
| `.deeper` | a folded "Going deeper" box | two to four |

Restraint is what makes a box stand out. Never put two boxes (walkthrough, key
number, takeaway, "Going deeper") back to back: at least a sentence of story goes
between them.

### Where the code goes

The code of the chunks and what they printed fold into "R code" lines, by
themselves:

- one at the end of each section (from a `##` heading to the next, `###` does not
  split; the text before the first heading is a section too), with every chunk
  that stands outside a box, those in lists and quotes included;
- one in each walkthrough and each "Going deeper" box, with the chunks of that box.

Where the code of a box runs after code of its section, the section's line says
"then the code of: ..." at that place. So put a chunk wherever it reads well in
`index.qmd`, above the first words that quote it: the reader does not see where
it stands, no sentence has to introduce or follow it, and code may use whatever
an earlier chunk made. Figures and tables stay where their chunk is.

### What a printout becomes

| The code prints | The main path shows |
|---|---|
| messages, loading and cleaning | nothing |
| a few rows of the data | nothing, or a small table of a few patients |
| one number | the number in a sentence; a key number if the chapter turns on it |
| numbers by group | a table, or a figure |
| a sum done step by step | a walkthrough |
| a test: statistic, degrees of freedom, p | a sentence: the difference, its interval, what it means |
| the summary of a model | the few rows that matter as a table, or a figure of estimates with their intervals |
| a large grid of correlations or loadings | a figure, or a trimmed table |
| a simulation | its result in a sentence or a figure |
| assumption checks, a second method or package | a sentence at most; the rest in "Going deeper" |

A table has at most about four short columns: a fifth scrolls out of sight on a
phone. On the main path it has at most about six rows, plain column names,
sensible rounding and a caption that states the point. Use a figure instead when
the pattern matters. A new figure that replaces a printout is
welcome. A figure or table that the main path refers to never sits in a folded
box.

### When to use a walkthrough

For a calculation that a reader can redo by hand, or follow in two to five steps.
Every number it needs is in the box, and it ends in a `.result` that answers the
title. A fitted model cannot be redone by hand: show its idea on a few patients,
or walk through reading its result, one step for each number that matters.

### Before and after

Before, as `intro` first had it: the reader meets code, a printout and symbols.

````
Take the first five patients, few enough to check by hand.

```{r}
#| chunk: five
five <- heart$chol[1:5]
five
mean(five)
```

Add them up, divide by how many there are. We write each value as \(x_i\) and
their average, or **mean**, as \(\bar{x}\):

$$\bar{x} = \frac{1}{n} \sum_{i=1}^{n} x_i$$

Now look at what we got.
````

After: the same chunk, so the slide that shows it does not change. In a step, the
first paragraph is the words and each further paragraph, after a blank line, is
set as numbers: keep those short. Write the chunk first in the box, so that R has
run it before the steps quote its values; it folds to the bottom by itself, below
the formula. With two chunks in a walkthrough, inline R may use only what ran
before it: a step cannot quote a value from a chunk further down.

````
One number should stand for everybody's cholesterol. The average is the obvious
one, so we try it on five patients, few enough to check by hand.

::: {.walkthrough title="What is the average cholesterol of the first five patients?"}
```{r}
#| chunk: five
five <- heart$chol[1:5]
five
mean(five)
```

1. Add up their five values, in mg/dL.

   `r paste(five, collapse = " + ")` = `r format(sum(five), big.mark = ",")`

2. Share the total out evenly among them.

   `r format(sum(five), big.mark = ",")` / `r length(five)` = `r mean(five)`

::: {.result}
The average is `r round(mean(five))` mg/dL, yet `r sum(five < mean(five))` of the
`r length(five)` patients are below it.
:::

::: {.formula}
$$\bar{x} = \frac{1}{n} \sum_{i=1}^{n} x_i$$

\(x_i\) is the value of one patient, \(n\) the number of patients.
:::
:::

We asked for a typical patient and got a number that describes none of them. This
equal share is the **mean**, and one value of `r max(five)` lifts it for everyone.
````

`.result` and `.formula` go directly inside the walkthrough, not inside a step.

### Key number, takeaway, going deeper

The body of a key number completes the sentence that the number starts.

````
::: {.keynumber value="`r round(100 * mean(heart$chol >= 240))`%"}
of the patients have high cholesterol: 240 mg/dL or more.
:::

That is every second patient, and it still says nothing about how high.

::: {.takeaway}
The mean tells you about the total, not about the patient in the middle.
:::

Measuring how high has one catch, for those who want it.

::: {.deeper title="Why divide by one less?"}
Text, math, footnotes, tables, chunks and figures.
:::
````

### Tables and figures

A chunk may print a raw result and `kable()` a table of it: the text goes to the
"R code" line, and to the slides that show the chunk's output, and the table to
the page.

````
```{r}
#| label: tbl-sex
#| tbl-cap: "Men have the lower average cholesterol."
by_sex <- aggregate(chol ~ sex, data = heart, FUN = mean)
by_sex
knitr::kable(data.frame(Sex = c("Women", "Men"), by_sex$chol),
             col.names = c("Sex", "Mean cholesterol (mg/dL)"),
             digits = 0)
```

@tbl-sex puts the women higher.
````

- The label `tbl-...` numbers the table, so that `@tbl-sex` can cite it. Without a
  number, leave the label out. A Markdown table takes a line `: Caption.` under it.
- Numeric columns align right by themselves; columns of formatted text
  (`sprintf`) need `align = "lrr"`.
- `kable()` of a named vector, or of a data frame with row names (from
  `aggregate()` it has none, from `rbind()` or `coef()` it often has), adds a
  column of names. Say `row.names = FALSE` unless that column is the point.
- A figure chunk is labelled `fig-...` and has `fig-cap` and `fig-alt`; cite it
  as `@fig-name`. A new caption still states the point.
- A number in a caption or alt text can be computed from an earlier chunk:
  `#| fig-cap: !expr sprintf("All %d patients.", nrow(heart))`.

### Size of figures

A figure fills the column: 350px on a phone, 676px on a wide screen. With no
settings (6.1 by 3.8, `_quarto.yml` and `quarto/theme.R`) its text is about 10px
on the one and 21px on the other. So:

- Leave `fig-width` out, and take it out where a chapter has it. Wider makes every
  letter too small on a phone, narrower makes it too big on a desktop. Choose only
  `fig-height`: about 2.4 for one strip, 3.8 by default, up to 7 for panels on top
  of each other.
- Set no text sizes: `geom_text()` and `annotate("text", ...)` without `size` are
  as large as the axis labels. If a size is unavoidable, at least `size = 4.6`
  there and `size = 13` in `element_text()`.
- No `theme_void()` or other complete theme, which brings back small text. Blank
  what you do not want with `theme(axis.text = element_blank(), ...)`.
- Many panels: one column (`ncol = 1`), or two with short panel titles, and a
  taller figure. More than about four panels with their own labels: draw the few
  that make the point, and the rest in "Going deeper". Many tiny panels without
  any text, one a patient, are fine.
- Long category names go on the vertical axis, broken with `\n` if need be. A
  legend or title that runs off the side is shortened; the caption carries the
  message.
- Slides show the same figure. Look at the slide too.

### Pitfalls

- Set `math: true` in the front matter if any text, box, title or caption has math.
  In `title`, `value` and `tbl-cap` write `$x^2$`: `\(` loses its backslash.
- A double quote in a title is `\"`. An inline R result that holds a quote breaks
  the box.
- One class per box, and no attribute but `title` (walkthrough, "Going deeper") or
  `value` (key number).
- A box cannot sit inside a list or a quote, a walkthrough cannot hold another,
  and headings stay out of walkthroughs, key numbers and takeaways.
- One short formula on each display line: two side by side, or a long chain,
  scroll sideways on a phone.
- A typed non-ASCII character in an R string, such as "²", comes out as
  `<U+00B2>` in figures and results. Write `"\u00b2"`.
- Inside `kable()` even `"\u2212"` or `"\u00b1"` comes out as `<U+2212>`: use a
  plain hyphen, or words.
- Two dollar signs in one row or header of a table become math. Write "US
  dollars", or escape them, and look at the table.
- Cite each footnote once, since a second mark lists it twice. Put no mark inside a
  `.result`, where it is printed as typed, and never two marks in a row: they
  read as one number.
- A display line of math that starts with "+", or a list item that starts with
  "(a)", becomes a list of its own.
- The theme draws `panel.grid.major`, so `panel.grid = element_blank()` leaves the
  lines. Blank `panel.grid.major`.
- A figure in a "Going deeper" box is numbered as well, so the numbers on the
  folded page may skip one.
- The render stops and names the chapter for an unknown class (a raw
  `<div class=...>` too), a missing title or value, a walkthrough without steps, a
  box never closed, a fence it cannot read, two chunks with one name, a named
  figure without `fig-alt`, a table in a `fig-` chunk, a reference in `fig-cap`,
  or a reference that leads nowhere.

## Code

- R only. Base R with `|>`, and `ggplot2`. Also available: `class`, `MASS`,
  `randomForest`, `glmnet`, `dbscan`, `survival`, and for the psychology course `lme4`,
  `lmerTest`, `lavaan`, `psych`, `mirt`, `metafor`, `GPArotation`. Nothing else: a new
  package changes `renv.lock`, and then every chapter has to be rendered again. The seven
  are from April 2024, to match R 4.3.3; lavaan 0.7-4 did not converge on our data.
- R is the source of every number. In sentences, boxes and titles, write inline R,
  and check that the sentence around it is true. `set.seed()` before anything
  random.
- Every analysis stays in a chunk that shows its code, and the code runs when
  copied in order. `#| include: false` is only for helpers that format or pick
  values for the text. `#| echo: false` is only for a chunk that lays out earlier
  results for the page: its code is in no "R code" line, and any text it prints
  shows.
- There is no need to merge chunks to save "R code" lines: the page does it. The
  chunks of `index.qmd` in order are the program.
- Chunks that `slides.yaml` names keep their name and the parts the slide shows.
  Do not merge two of them, and add no code to a chunk whose code a slide shows,
  nor printing to one whose output it shows. Where the slide shows the code, make
  the page's table in the next chunk, with `#| echo: false`.
- One figure in a chunk, and no table in a figure chunk: that would break the
  figure's number and every citation of it, so the render stops.
- Name a chunk that the slides use: a figure by its `label`, anything else with
  `#| chunk: name`, also beside a `tbl-` label.
- Lines of at most 66 characters, so that they fit a slide.
- Plots take their look from `quarto/theme.R`. For two groups use `#0f7981` and
  `#8a4b00`, and tell groups apart by more than colour.

## Slides

- 15 to 22 slides that tell the same story, not a copy of the text: one idea on
  a slide, few words, the talking in `notes`. Every slide has notes.
- Math is `\( \)` and `$$ $$`, never a single `$`.
- `split` suits short code beside its output. Use `content` for code wider than
  44 characters or longer than 8 lines.
- A slide shows a chunk's code, printed text or figure, never its table or a box.
- Rewriting a chapter keeps its slides. Change a slide only where the rewrite
  breaks it: a chunk name, a figure, or a claim that the chapter no longer makes.

## Done, for a chapter

- The main path has 1,500 to 2,000 words and makes sense with everything folded.
- No text there refers to a printout or to code; no column names; every term is
  explained at first use.
- Nothing the chapter taught before is lost.
- No figure or table that the main path cites sits in a folded box.
- `git diff` of its `chunks.json` shows the hashes and only the changes to results
  that you meant and can explain. The numbers that chapters share still hold.
- The rules on simulated data, care and statistics are kept.
- `mise run render content/lectures/<course>/<chapter>` and `mise run build` pass;
  the build checks `slides.yaml`.
- You looked at the page on a phone and a desktop width, folded and opened, and
  could read every figure on the phone.
- A rewrite changes only the chapter's own directory. A wish for another
  component, other data or a change of `_index.md` goes to whoever asked for it.
