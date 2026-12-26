---
title: Asking a Fair Question
description: >-
  The doctor says high cholesterol is why these patients get chest pain when
  they exercise. Before we agree, we need to know what we compared, who else is
  in the room, how the patients got into the folder, and what result would prove
  the claim wrong.
date: 2020-09-24T00:00:00.000Z
weight: 30
tags:
  - hypothesis
  - study-design
  - r
math: true
aliases:
  - /lectures/biostat-ukrida/03-hypothesis/
  - /lectures/biostat-ukrida/03-hypothesis/slide/
  - /note/biostat-ukrida/03-hypothesis/
  - /note/biostat-ukrida/03-hypothesis/slide/
params:
  kind: lecture
---


The doctor is back, holding a coffee and a theory.

"It is the cholesterol," the doctor says. "High cholesterol is why these people
get chest pain when they exercise. Look in the folder and show me."

Our folder records that pain, yes or no, for each of the 303
patients. Doctors call chest pain from a heart that gets too little blood
*angina*. Cholesterol is there too, the fatty substance in the blood, in
milligrams per tenth of a litre (mg/dL). This looks like a five-minute job.

## Compare and announce

The obvious move: split patients by the pain and compare their
cholesterol.

{{% lectures/table %}}
<div class="table-scroll">

| Patients         | How many | Average cholesterol |
|:-----------------|---------:|--------------------:|
| With the pain    |       99 |                 251 |
| Without the pain |      204 |                 244 |

</div>
<!--slot-->
Average in mg/dL: a little higher with the pain.
{{% /lectures/table %}}

Or turn it round, and count 240 or more as high.

Then 37% of those with high
cholesterol have the pain, against
28% of the rest. The doctor was right,
and it is not even lunch.

<figure id="fig-naive">
<img src="figures/fig-naive-1.svg" alt="Two rows of dots, one dot for each patient, for those with and without chest pain in exercise. Both clouds cover about the same range, from below 200 to above 350 mg/dL, and the line at the average of the patients with pain sits only slightly to the right." loading="lazy">
<figcaption>Figure 1: Each dot is a patient, and the upright line is the average of the group. The two groups lie almost on top of each other.</figcaption>
</figure>

What does that little step in <a href="#fig-naive" class="quarto-xref">Figure 1</a> prove? That cholesterol causes the
pain? That other patients would show it too? We cannot say what it is worth.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
aggregate(chol ~ exang, data = heart,
          FUN = function(x) c(n = length(x), mean = mean(x)))
```

      exang   chol.n chol.mean
    1     0 204.0000  243.8480
    2     1  99.0000  251.2424

``` r
high <- heart$chol >= 240
tapply(heart$exang, high, mean)
```

        FALSE      TRUE 
    0.2770270 0.3741935 

``` r
library(ggplot2)
heart$pain <- factor(heart$exang, labels = c("No pain", "Pain"))
middle <- aggregate(chol ~ pain, data = heart, FUN = mean)
set.seed(1) # scatter the dots the same way every time
ggplot(heart, aes(chol, 0, colour = pain)) +
  geom_jitter(height = 0.3, width = 0, alpha = 0.5, size = 1.8) +
  geom_vline(data = middle, aes(xintercept = chol),
             linewidth = 0.8) +
  facet_wrap(~pain, ncol = 1) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
                      guide = "none") +
  labs(x = "Cholesterol (mg/dL)", y = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

{{% /lectures/code %}}

## What did we actually compare?

Each patient is a **case**, one row of the folder. What we record about each,
and what can differ, is a **variable**: a number, such as
cholesterol, or a yes or no, such as the pain. The kind decides which tools we
may use later.

The doctor's sentence makes cholesterol the presumed cause (the **independent
variable**) and the pain the presumed effect (the **dependent variable**).
Stress *presumed*. A photograph of two people on the floor does not say who
pushed whom. Somebody with long-standing chest pain may have been put on a diet,
which would change their cholesterol. The roles come from the doctor, not from
the data.

## Strangers, or the same patient twice

To learn whether training made you faster, you could race a neighbour, or race
yourself from last month.

We raced the neighbour: one set of people against another. That comparison is
**between-subject**, and age, sex and habits come along with it.
**Within-subject** means measuring the same patient twice, so each is their own
yardstick. It costs a second visit, and time itself can change things. Our
folder has one visit per patient.

## A third party in the room

Among schoolchildren, those with bigger shoes read better. Shoes do not teach
reading: age does both.

If something is linked to cholesterol *and* to the pain, it can manufacture a
difference between our groups, or hide one. Such a variable is a
**confounder**.

<figure id="fig-confounding">
<img src="figures/fig-confounding-1.svg" alt="Diagram with three boxes. Sex at the top has arrows down to Cholesterol and to Chest pain in exercise. A dashed arrow with a question mark runs from Cholesterol to Chest pain in exercise." loading="lazy">
<figcaption>Figure 2: A confounder is linked to both ends. The dashed arrow is the doctor’s claim, still unproven.</figcaption>
</figure>

The folder has a candidate: sex.

{{% lectures/table %}}
<div class="table-scroll">

| Sex   | How many | Average cholesterol | With the pain |
|:------|---------:|--------------------:|--------------:|
| Women |       96 |                 261 |           23% |
| Men   |      207 |                 239 |           37% |

</div>
<!--slot-->
Sex is linked to both.
{{% /lectures/table %}}

The remedy is to compare like with like: women with women, men with men. Within
one group, sex cannot explain anything. This is called **stratifying**.

{{% lectures/walkthrough id="1" %}}
What is the gap among women, and among men?
<!--slot-->

1.  Everybody: the average with the pain, minus the average without.

    251.2 − 243.8 = 7.4

2.  Women only.

    272.5 − 258.0 = 14.5

3.  Men only.

    245.2 − 235.8 = 9.4

{{% lectures/result %}}

The gap is 7 mg/dL for everybody, but larger in *both* halves.

{{% /lectures/result %}}
{{% lectures/formula %}}

Call the average cholesterol with the pain <span class="lc-nowrap">\(\bar{x}_1\),</span> and without it
<span class="lc-nowrap">\(\bar{x}_0\).</span> The gap is

$$d = \bar{x}_1 - \bar{x}_0$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
gap <- function(d) {
  mean(d$chol[d$exang == 1]) - mean(d$chol[d$exang == 0])
}
c(everyone = gap(heart),
  women = gap(subset(heart, sex == 0)),
  men = gap(subset(heart, sex == 1)))
```

     everyone     women       men 
     7.394385 14.527027  9.361139 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

How can both parts beat the whole? Men make up
78% of the patients with the pain and
64% of those without. Men tend to have
lower cholesterol, so they drag down the average of the pain group. Sex was
hiding part of the difference.

Age does the opposite. Cholesterol rises with age here, and the pain is more
common from 50 on.

Compare within age groups, then average the gaps by group size, and the gap
shrinks from 7.4 to
5.5: part of the first step was age in
disguise. For the two sexes, the same kind of average gives
11.0. None of
these gaps is precise. And smoking, weight and medicines were never recorded.

{{% lectures/deeper %}}
The age groups one by one, and what is not a confounder
<!--slot-->

The gap within age groups, like the gap within the sexes, is an average of
smaller gaps, weighted by the size of each group:

$$d_{w} = \sum_{g} \frac{n_g}{n} \, d_g$$

Here \(d_g\) is the gap inside group <span class="lc-nowrap">\(g\),</span> \(n_g\) the number of patients in
it, and \(n\) the number in all. These are the groups by age:

<div class="table-scroll">

| Age         | Patients | Gap in mg/dL |
|:------------|---------:|-------------:|
| Under 50    |       88 |         12.8 |
| 50 to 59    |      125 |         12.0 |
| 60 and over |       90 |        -10.6 |

</div>

They do not even agree: among patients of 60 and over, those with the pain had
the *lower* cholesterol. One average hides that. With groups this small it may
well be luck, but look at the parts before you trust the average.

Not every third variable is a confounder. A variable that the cause changes, and
that then changes the effect, is something else: a step on the way, not an
outsider. Stratifying by such a step would remove part of the very effect we are
looking for.

{{% lectures/code %}}

``` r
parts <- split(heart, heart$age_group)
knitr::kable(
  data.frame(
    c("Under 50", "50 to 59", "60 and over"),
    as.vector(sapply(parts, nrow)),
    as.vector(sapply(parts, gap))
  ),
  col.names = c("Age", "Patients", "Gap in mg/dL"),
  digits = 1, align = "lrr"
)
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/takeaway %}}

Before believing a difference, ask what else differs between the two groups.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
boxes <- data.frame(x = c(0.5, 0, 1), y = c(1, 0, 0),
  name = c("Sex", "Cholesterol", "Chest pain\nin exercise"))
tip <- arrow(length = unit(3, "mm"), type = "closed")
ggplot(boxes, aes(x, y)) +
  annotate("segment", x = c(0.4, 0.6), y = 0.9,
           xend = c(0.07, 0.93), yend = 0.2, arrow = tip) +
  annotate("segment", x = 0.27, y = 0, xend = 0.7, yend = 0,
           linetype = "dashed", arrow = tip) +
  annotate("text", x = 0.48, y = 0.14, label = "?", size = 8) +
  geom_label(aes(label = name)) +
  coord_cartesian(xlim = c(-0.2, 1.22), ylim = c(-0.15, 1.1)) +
  theme(axis.text = element_blank(),
        axis.title = element_blank(),
        panel.grid.major = element_blank())
```

``` r
aggregate(cbind(chol, exang) ~ sex, data = heart, FUN = mean)
```

      sex     chol     exang
    1   0 261.3021 0.2291667
    2   1 239.2899 0.3719807

{{% lectures/then %}}
What is the gap among women, and among men?
{{% /lectures/then %}}

``` r
heart$age_group <- cut(heart$age, c(0, 49, 59, 100),
                       c("under 50", "50s", "60 and over"))
within_gap <- function(group) {
  parts <- split(heart, group)
  sum(sapply(parts, gap) * sapply(parts, nrow)) / nrow(heart)
}
c(nothing = gap(heart),
  sex = within_gap(heart$sex),
  age = within_gap(heart$age_group))
```

      nothing       sex       age 
     7.394385 10.997856  5.522699 

{{% lectures/then %}}
The age groups one by one, and what is not a confounder
{{% /lectures/then %}}
{{% /lectures/code %}}

## Who is not in the folder

A club admits people who can sing or dance well. Inside it, the poor singers
are mostly good dancers, because they had to be good at something to get in.

Our folder has a door too: every patient in it was **referred**, already sent
for a heart examination. When the way in is related to what we study, we have
**selection bias**. To see it, let us invent the town around the clinic. It is
**simulated**: cholesterol and exercise pain have nothing to do with each other
there. People are sent to us mostly for pain, sometimes for high cholesterol,
and now and then for neither.

{{% lectures/walkthrough id="2" %}}
Who ends up inside the clinic of an invented town?
<!--slot-->

1.  Take 300 townspeople with high cholesterol and
    700 with normal. One in five has the pain.

    high: 60, normal: 140

2.  The clinic gets six in ten of those with pain.

    high: 36, normal: 84

3.  Of the rest, it gets three in ten if cholesterol is high, else one in ten.

    high: 72, normal: 56

4.  Of those who arrived, count the share.

    high: 36 of 108

    normal: 84 of 140

{{% lectures/result %}}

In the clinic, 33%
of those with high cholesterol have the pain, against
60% of
the others. In the town it was 20% for both.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
set.seed(3)
town <- data.frame(high_chol = runif(1e5) < 0.3,
                   pain = runif(1e5) < 0.2)
chance <- with(town,
  ifelse(pain, 0.6, ifelse(high_chol, 0.3, 0.1)))
clinic <- town[runif(1e5) < chance, ]
rbind(town = tapply(town$pain, town$high_chol, mean),
      clinic = tapply(clinic$pain, clinic$high_chol, mean))
```

               FALSE      TRUE
    town   0.2002490 0.1978949
    clinic 0.6035388 0.3243293

``` r
people <- c(high = 300, normal = 700)
with_pain <- 0.2 * people
without <- people - with_pain
seen_pain <- 0.6 * with_pain
seen_without <- c(0.3, 0.1) * without
seen_pain / (seen_pain + seen_without)
```

         high    normal 
    0.3333333 0.6000000 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Nothing protects anybody. A person with normal cholesterol needed another reason
to come, and pain was usually it. The computer, playing these rules with 100,000
people, finds much the same.

So a link seen in referred patients may be weaker, stronger, reversed or missing
in people at large. The cure is **random sampling**, where chance picks who is
studied. A clinic cannot do that, but it can say whom its results describe.

## The clinic can bend the numbers too

Once patients are in, how we treat and record them can tilt the result, which
is called **bias**. The doctor asks, "You do get a tight chest on the stairs,
don't you?" A polite, worried patient agrees. That is **information bias**;
memory does it too.

- **Detection:** a high cholesterol earns a longer treadmill test, so more pain
  is found there.
- **Performance:** the staff fuss over dieters. Was it the diet or the fuss?
- **Attrition:** if the patients getting worse leave, any diet looks good. What
  matters is *why* they left, not only how many.
- **Reporting:** we try several comparisons, or cut-offs for "high", and show the
  one that "worked".

Two habits help: **blinding**, which hides who is in which group, and writing
down the question and analysis *before* looking.

## Noise averages out, a crooked ruler does not

One bathroom scale wobbles from morning to morning. Another starts at two
kilos. Weighing more often helps only with the first.

The wobble is **random error**. The head start is **systematic error**, the same
push every time, and confounding and bias are of that kind.

Let us treat the folder as the truth and draw pretend studies from it by chance.
Then we break the machine: blood from patients with pain goes to an analyser
that reads 10 mg/dL too high.

<figure id="fig-errors">
<img src="figures/fig-errors-1.svg" alt="Two panels of dots. With 100 patients a study, both clouds are wide, from about 20 below zero to more than 40. With 1,600 they are narrow. The cloud of the sound machine is centred on the dashed line at about 7, and the cloud of the broken machine about 10 to the right of it." loading="lazy">
<figcaption>Figure 3: One dot, one pretend study. More patients squeeze the cloud, but the broken machine stays off the truth (dashed line).</figcaption>
</figure>

A study of 100 patients typically strays 11 mg/dL,
one of 1,600 only 3. The broken machine stays about
10 off at every size: a very
precise wrong answer.

{{% lectures/takeaway %}}

More patients shrink the noise, never the fault.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
The pretend studies in numbers
<!--slot-->

For each size we drew 2,000 studies from the folder with the sound machine and
2,000 with the broken one, putting each patient back before the next draw.

{{% lectures/table %}}
<div class="table-scroll">

| Patients | Sound | Broken | Spread |
|---------:|------:|-------:|-------:|
|      100 |   7.6 |   17.0 |   10.9 |
|      400 |   7.4 |   17.4 |    5.5 |
|    1,600 |   7.4 |   17.5 |    2.7 |

</div>
<!--slot-->
Average gap in mg/dL, and the spread of the sound one.
{{% /lectures/table %}}

The **spread** is the standard deviation of the gaps, the typical size of the
random error. It roughly halves each time we take four times as many patients.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
one_study <- function(n, fault = 0) {
  d <- heart[sample(nrow(heart), n, replace = TRUE), ]
  d$chol <- d$chol + fault * d$exang
  gap(d)
}
set.seed(4)
errors <- sapply(c(100, 400, 1600), function(n) {
  sound <- replicate(2000, one_study(n))
  broken <- replicate(2000, one_study(n, fault = 10))
  c(n = n, sound = mean(sound), broken = mean(broken),
    spread = sd(sound))
})
round(errors, 1)
```

            [,1]  [,2]   [,3]
    n      100.0 400.0 1600.0
    sound    7.6   7.4    7.4
    broken  17.0  17.4   17.5
    spread  10.9   5.5    2.7

``` r
set.seed(4)
studies <- expand.grid(i = 1:200, n = c(100, 1600),
                       fault = c(0, 10))
studies$gap <- mapply(one_study, studies$n, studies$fault)
studies$machine <- ifelse(studies$fault == 0, "Sound", "Broken")
studies$size <- factor(studies$n, labels = c(
  "Studies of 100 patients", "Studies of 1,600 patients"))
ggplot(studies, aes(gap, machine, colour = machine)) +
  geom_jitter(height = 0.25, width = 0, alpha = 0.4) +
  geom_vline(xintercept = gap(heart), linetype = "dashed") +
  facet_wrap(~size, ncol = 1) +
  scale_colour_manual(
    values = c(Sound = "#0f7981", Broken = "#8a4b00"),
    guide = "none"
  ) +
  labs(x = "Gap in cholesterol (mg/dL)", y = NULL) +
  theme(panel.grid.major.y = element_blank())
```

{{% /lectures/code %}}

## Five ways to answer the doctor

So calibrate the machine. But what would deserve belief? A plan for
who is measured, and when, is a **study design**.

<figure id="fig-designs">
<img src="figures/fig-designs-1.svg" alt="Four rows along a line from past through today to later. Cross-sectional is a single dot at today. Case-control is an arrow from today back to the past. Cohort is an arrow from today to later. Randomised trial is an arrow from today to later that starts with a diamond, where chance decides." loading="lazy">
<figcaption>Figure 4: Which way each design looks in time. Not shown: a systematic review, which collects the studies of others.</figcaption>
</figure>

From top to bottom in <a href="#fig-designs" class="quarto-xref">Figure 4</a>, each is a stronger reply on the question of
cause. Our folder is **cross-sectional**, a snapshot: it shows what goes
together, not what came first. A **case-control** study starts from people with
and without the pain and looks back. A **cohort** follows people from their
cholesterol onwards. Neither escapes confounding.

A **randomised controlled trial** adds what the others lack. We cannot give
people high cholesterol, but chance can decide who gets it lowered. **Random
assignment** balances confounders on average, unrecorded ones included. It
answers a slightly different question, whether lowering cholesterol helps, and
it is costly. The order is a rule of thumb: a careless trial can be worth less
than a careful cohort.

{{% lectures/deeper %}}
Each design up close, and how to read a paper
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| Design            | What we do          | Left open                     |
|:------------------|:--------------------|:------------------------------|
| Cross-sectional   | Measure once        | Which came first; confounding |
| Case-control      | Start from the pain | Old records; confounding      |
| Cohort            | Follow for years    | Confounding                   |
| Randomised trial  | Chance treats       | Other kinds of people         |
| Systematic review | Judge all studies   | Their flaws                   |

</div>
<!--slot-->
What each design would do with the doctor's claim.
{{% /lectures/table %}}

A **case-control** study starts from the outcome and looks back. It takes people
with and without the pain and looks up their earlier cholesterol. It suits rare
outcomes and can examine many possible causes at once. Choosing fair controls is
the hard part, and confounding remains.

A **cohort** study measures cholesterol in people without pain and follows them.
It starts from the possible cause and looks forward, so the order is known and
the risk of getting the pain can be counted. It is slow, and people drop out. It
can also be rebuilt from old records, which is faster but leaves us with
whatever somebody once wrote down.

A **systematic review** searches for every study by a rule fixed in advance and
appraises each one. If they are similar enough, a **meta-analysis** pools their
numbers. It inherits their flaws, and it can miss studies that nobody
published. Single case reports and case series sit below all of these: they
raise ideas, and have no comparison to test them.

When you read a paper, find these first: the cases, the variables, the design
and the claim it set out to test.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
kinds <- c("Randomised\ntrial", "Cohort", "Case-control",
           "Cross-\nsectional")
ways <- data.frame(y = 1:4, kind = kinds,
  from = c(0, 0, 0, 0), to = c(1, 1, -1, 0),
  what = c("chance decides", "wait for the pain",
           "look back", "measure once"),
  at = c(0.5, 0.5, -0.5, 0))
tip <- arrow(length = unit(3, "mm"), type = "closed")
ggplot(ways) +
  geom_segment(data = ways[1:3, ],
               aes(x = from, xend = to, y = y, yend = y),
               arrow = tip, linewidth = 0.8, colour = "#0f7981") +
  geom_point(aes(from, y), size = 4,
             shape = c(18, 16, 16, 16)) +
  geom_text(aes(at, y + 0.38, label = what)) +
  scale_x_continuous(limits = c(-1.25, 1.25),
                     breaks = c(-1, 0, 1),
                     labels = c("Past", "Today", "Later")) +
  scale_y_continuous(breaks = 1:4, labels = kinds,
                     limits = c(0.7, 4.6)) +
  labs(x = NULL, y = NULL) +
  theme(panel.grid.major.y = element_blank())
```

{{% /lectures/code %}}

## A claim that is able to fail

"It may rain tomorrow, or it may not" is never wrong, and so tells you nothing.
"Cholesterol has something to do with it" is the same. We need a
**hypothesis**: a statement that data could contradict. About all patients like
ours, we state two. The **null hypothesis**: average cholesterol is the same
with and without the pain. The **alternative**: it differs, either way.

{{% lectures/deeper %}}
Theory, symbols and one-sided claims
<!--slot-->

A **theory** is a broad explanation: narrowed arteries starve a working heart,
and cholesterol helps to narrow them. A hypothesis is a specific statement drawn
from it.

The null hypothesis is written \(H_0\) and the alternative <span class="lc-nowrap">\(H_1\).</span> With
\(\mu_1\) the mean cholesterol of patients with the pain and \(\mu_0\) without:

$$H_0: \mu_1 = \mu_0$$

$$H_1: \mu_1 \neq \mu_0$$

This \(H_1\) is **two-sided**: a difference either way counts. The doctor's
claim points one way, so we could write <span class="lc-nowrap">\(H_1: \mu_1 > \mu_0\),</span> a **one-sided**
hypothesis. That choice must be made before seeing the data. We have seen it, so
two-sided it is.

{{% /lectures/deeper %}}

Is our gap of 7 mg/dL big? We cannot tell until we know what
gaps luck throws up on its own. If the null hypothesis is true, the tags "pain"
and "no pain" mean nothing, and we may deal them out again. Try it on four
patients.

{{% lectures/walkthrough id="3" %}}
How often can luck alone make a gap this large?
<!--slot-->

1.  Two patients without the pain have 233 and 250,
    two with it 354 and 211. Their gap:

    282.5 − 241.5 = 41

2.  With no link, the two "pain" tags could sit on any two of the four:
    6 ways.

3.  Work out the gap for each way.

    −41, +63, −80, +80, −63, +41

4.  Count the ways with a gap of 41 or more, up or down.

    6 of 6

{{% lectures/result %}}

Luck does this every time. A gap of 41 looks big, yet four patients
are far too few to tell.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$p = \frac{\text{ways at least as large}}{\text{all ways}}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
few <- c(head(which(heart$exang == 0), 2),
         head(which(heart$exang == 1), 2))
four <- heart$chol[few]
four
```

    [1] 233 250 354 211

``` r
pairs <- combn(4, 2) # every way to give two the pain tag
gaps <- apply(pairs, 2, function(i) {
  mean(four[i]) - mean(four[-i])
})
gaps
```

    [1] -41  63 -80  80 -63  41

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

With all 303 patients, the computer deals the tags
10,000 times.

<figure id="fig-shuffle">
<img src="figures/fig-shuffle-1.svg" alt="Histogram of the gaps from the shuffles, a bell centred on zero that reaches from about 20 below to 20 above. Dashed lines stand at about 7 below and 7 above zero, and the bars outside them are coloured brown." loading="lazy">
<figcaption>Figure 5: Gaps made by luck alone in 10,000 shuffles. The brown bars, outside the dashed lines, are at least as far from zero as our own gap.</figcaption>
</figure>
{{% lectures/keynumber %}}
24
<!--slot-->

shuffles in 100 give a gap as large as ours or larger, one way or the other,
with no link at all between pain and cholesterol.

{{% /lectures/keynumber %}}

This is the **p-value**: the chance of a gap at least this large, *if the null
hypothesis is true*. It is **not** the chance that the null hypothesis is true.

A gap that luck makes this easily is no reason to drop that hypothesis. We
**fail to reject** it, which is not the same as showing it is true. A **95%
confidence interval** gives the true differences that fit our data reasonably
well.

Ours runs from about 5 mg/dL *lower* with the pain to
20 mg/dL higher. No difference fits, and so does a
difference of 15. Had we **rejected** the null hypothesis, we still could not
have said that cholesterol causes anything: confounders, selection and the
snapshot would remain.

{{% lectures/deeper %}}
What the shuffle and the interval assume
<!--slot-->

The shuffle assumes that patients are independent of each other, one row each,
and that under the null hypothesis the two groups have the same distribution of
cholesterol, so that any patient could carry either tag. One patient of this
folder is entered twice, which is too little to matter here.

The 95% describes the method: over many studies, about 95 in 100 intervals built
this way contain the true difference. The method here is Welch's, which comes in
a later chapter. It needs independent patients, and groups large enough for
their averages to behave.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(2020)
shuffled <- replicate(10000, {
  mixed <- heart
  mixed$exang <- sample(heart$exang)
  gap(mixed)
})
mean(abs(shuffled) >= abs(gap(heart)))
```

    [1] 0.2433

``` r
welch <- t.test(heart$chol[heart$exang == 1],
                heart$chol[heart$exang == 0])
c(welch$conf.int)
```

    [1] -4.826846 19.615616

{{% /lectures/code %}}

## What we can tell the doctor

> In these 303 referred patients, those with exercise pain had an
> average cholesterol 7 mg/dL higher (95% interval from
> 5 lower to 20 higher). That
> is weak evidence of any difference, and it cannot show that cholesterol causes
> the pain.

The doctor frowns. "So I am wrong?"

No. We have not shown that. We have a snapshot of selected people, a gap that
moves with age and sex, and too much uncertainty to tell. But before blaming
anything, we now know what to check: what we compared, what else differs, who
never got in, what could tilt the result, which design shows what came first,
and which result would prove the claim wrong.

The doctor taps the table. "Then design me a study. How many patients?"

We have a fair question and a design. How sure must we be, and how many patients
do we need? That is [How Sure, How Many?](/lectures/biostatistics/power/)
