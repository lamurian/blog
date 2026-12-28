---
title: The Missing Rows
description: >-
  Among people with heart disease, the heavier ones in a US survey died a little
  less often. Every row is honest. We ask what the rows that are not there have
  to do with it, at the start of a study and along the way.
date: 2022-05-14T00:00:00.000Z
weight: 30
tags:
  - causal-inference
  - study-design
  - r
math: true
aliases:
  - /lectures/causal/selection/
  - /lectures/causal/selection/slide/
params:
  kind: lecture
---


Leaving a column alone is easy. A row that never reached the file is harder.

The doctor has been reading the American health records that the statistician
brought. "Among people with heart disease, the heavier ones die *less* often.
Have I been worrying them for nothing?"

The statistician asks something else. "Who is in your table?"

## The heavier patients died less

These are real people, not our clinic's patients:
9,218 adults in the United States, aged 40 to 79, examined in a
national health survey from 2005 to 2010. Public death records, with a few
details altered to protect people, say who had died by the end of 2019. At the
examination 752 said they had been told of coronary heart
disease or a heart attack. We call them the heart patients.

The **body mass index**, or BMI, is weight in kilograms divided by height in
metres, twice. **Normal weight** runs from 18.5 up to 25, **overweight** up to
30, and **obese** from 30 on.

We leave out 14 heart patients with no measured BMI,
and 4 below 18.5, too few to judge, which leaves
734. Older people die more, whatever they weigh, so we hold
age and sex equal. A **hazard ratio** then compares how fast people die in two
groups, taking it that their ratio stays the same over the years ([Most Are Still Alive](/lectures/statistics/survival/)). A ratio of 1
means the same pace, and below 1 means fewer deaths.

{{% lectures/table id="tbl-patients" %}}

<div class="table-scroll">

| BMI range     | People | Died |        Hazard ratio |
|:--------------|-------:|-----:|--------------------:|
| Normal weight |    128 |  50% |                   1 |
| Overweight    |    243 |  44% | 0.78 (0.57 to 1.06) |
| Obese         |    363 |  42% | 0.83 (0.62 to 1.11) |

</div>

<!--slot-->
Table 1: Heart patients, US adults examined 2005 to 2010. Ratios are for equal age and sex, against normal weight, with 95% intervals.
{{% /lectures/table %}}

The heavier patients died less often (<a href="#tbl-patients" class="quarto-xref">Table 1</a>). For equal age and sex,
the pace of dying was 22% lower with overweight and
17% lower with obesity.

Now read the intervals. For obesity, plausible values run from
0.62 to 1.11 (a 95% confidence
interval), and both intervals include 1. The file shows neither that heavier
patients die less nor, as the doctor had taken for granted, that they die more.

If there were no difference at all, a gap as large as the one for obesity would
turn up in about 21 studies in 100
(p = 0.21). So why call it a riddle? Look at people in the same
file who had no heart disease and had never smoked. There obesity goes with
**more** deaths, a ratio of 1.28
(1.01 to 1.63). With smokers, past and present, left in, it does not (<a href="#fig-three" class="quarto-xref">Figure 1</a>).

<figure id="fig-three">
<img src="figures/fig-three-1.svg" alt="Hazard ratios for overweight and obesity in three groups. In heart patients both lie below 1, at 0.78 and 0.83, with wide bars that cross 1. In all people without heart disease they are 0.84 and 0.95. In people without heart disease who never smoked they are 0.99 and 1.28, and the bar for obesity lies just above 1." loading="lazy">
<figcaption>Figure 1: Against normal weight, in three groups. Right of the line means more deaths, left of it fewer. Bars are 95% intervals.</figcaption>
</figure>

Such a turnabout in people who already have a disease has been reported often
enough to be named the **obesity paradox**.[^1] Our file shows at most a
faint one. Such a turnabout can arise without any protection at all.

{{% lectures/code %}}

``` r
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
cohort$high <- with(cohort, sbp >= 140 | dbp >= 90 | treated == 1)
# dead within 9 years of the examination
cohort$dead <- cohort$died == 1 & cohort$months <= 108
c(people = nrow(cohort), heart_disease = sum(cohort$heart))
```

           people heart_disease 
             9218           752 

``` r
sized <- cohort[!is.na(cohort$bmi), ]
sum(sized$heart)                      # heart patients measured
```

    [1] 738

``` r
sum(sized$heart == 1 & sized$bmi < 18.5)
```

    [1] 4

``` r
sized <- sized[sized$bmi >= 18.5, ]
sized$size <- cut(sized$bmi, c(18.5, 25, 30, Inf), right = FALSE,
                  labels = c("normal", "over", "obese"))
patients <- sized[sized$heart == 1, ]
table(patients$size)
```

    normal   over  obese 
       128    243    363 

``` r
round(100 * tapply(patients$died, patients$size, mean))
```

    normal   over  obese 
        50     44     42 

``` r
library(survival)
ratios <- function(d, model = Surv(months, died) ~
                                 size + age + sex) {
  s <- summary(coxph(model, data = d))$conf.int
  s <- s[c("sizeover", "sizeobese"), ]
  data.frame(size = c("Overweight", "Obese"), ratio = s[, 1],
             low = s[, 3], high = s[, 4], row.names = NULL)
}
plain <- ratios(patients)
plain
```

            size     ratio       low     high
    1 Overweight 0.7771676 0.5692442 1.061038
    2      Obese 0.8301731 0.6199104 1.111753

``` r
free <- sized[sized$heart == 0, ]
never <- free[free$smoking == "never", ]
others <- ratios(free)
clean <- ratios(never)
others
```

            size     ratio       low      high
    1 Overweight 0.8391672 0.7278126 0.9675589
    2      Obese 0.9502466 0.8274360 1.0912850

``` r
clean
```

            size    ratio      low     high
    1 Overweight 0.992023 0.769772 1.278443
    2      Obese 1.282287 1.006564 1.633537

``` r
library(ggplot2)
groups <- c(
  sprintf("Heart patients (%s)",
          format(nrow(patients), big.mark = ",")),
  sprintf("No heart disease (%s)",
          format(nrow(free), big.mark = ",")),
  sprintf("No heart disease, never smoked (%s)",
          format(nrow(never), big.mark = ",")))
three <- cbind(rbind(plain, others, clean),
               group = factor(rep(groups, each = 2), groups))
three$size <- factor(three$size, c("Obese", "Overweight"))
ggplot(three, aes(ratio, size)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_segment(aes(x = low, xend = high, yend = size),
               linewidth = 1, colour = "#0f7981") +
  geom_point(size = 3.5, colour = "#0f7981") +
  facet_wrap(~group, ncol = 1) +
  scale_x_log10(breaks = c(0.6, 0.8, 1, 1.25, 1.6)) +
  labs(x = "Hazard ratio", y = NULL)
```

{{% /lectures/code %}}

## A table of patients has a door

Picture a choir that takes anybody with a strong voice, and anybody who reads
music well. Inside, those with weak voices all read music, or they would not
be there. In the choir, voice and reading look like rivals, though out in
town they have nothing to do with each other.

Heart disease is a door like that, one that nobody wants to pass. Extra weight
pushes people towards it, and so do other things. A patient of normal weight came
through without that push, and so more likely had another one.

In a causal diagram, heart disease is here a **collider**, a thing that two
arrows point into ([Reading the Arrows](/lectures/causal-inference/diagrams/)). Keeping
only heart patients holds it still, which ties its causes together. This is one
kind of **selection bias**.[^2]
[The People Who Never Came](/lectures/community-epidemiology/population/) met its cousin in
hospital records.

<figure id="fig-door">
<img src="figures/fig-door-1.svg" alt="A diagram. Arrows from extra weight and from another cause both point into heart disease, which is framed as the way into the table. From heart disease an arrow points to death. Extra weight and the other cause also have their own arrows to death. No arrow joins weight and the other cause." loading="lazy">
<figcaption>Figure 2: A drawing of ideas, not data. The frame marks the column by which the rows were chosen.</figcaption>
</figure>

Can a door really turn a harm into a seeming benefit? Real records cannot say,
so we **invent a town** and set the truth ourselves. Extra weight does harm
there, and half the people carry it. One in ten, without regard to weight, has a
fault in the arteries that no file records. It makes heart disease both far more
likely and far more deadly. We made it strong on purpose.

{{% lectures/walkthrough id="1" %}}
Do the heavier patients die less in the invented town?
<!--slot-->

1.  Take 4,000 people of usual weight and 4,000 with extra
    weight. In each group 400 have the fault.

2.  Heart disease strikes 5 in 100 people of
    usual weight without the fault and 50 with
    it. With extra weight the figures are 15
    and 60 in 100.

    usual: 180 +
    200 =
    380 patients

    extra: 540 +
    240 =
    780 patients

3.  A patient of usual weight dies with a chance of
    20 in 100 without the fault and
    60 with it. Extra weight raises both by 5.

    usual: 36 +
    120 =
    156 deaths, or 41 in 100

    extra: 135 +
    156 =
    291 deaths, or 37 in 100

{{% lectures/result %}}

Patients with extra weight die less, 37 against
41 in 100, although extra weight adds to the risk of
every single one of them.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{risk} = \sum_{f} s_f \, r_f$$

\(f\) stands for "with the fault" or "without it". Among the patients being
compared, \(s_f\) is the share of each and \(r_f\) their risk.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
hand <- data.frame(
  weight = c("usual", "usual", "extra", "extra"),
  fault  = c("no", "yes", "no", "yes"),
  people = c(3600, 400, 3600, 400),
  ill    = c(0.05, 0.50, 0.15, 0.60), # chance of heart disease
  dies   = c(0.20, 0.60, 0.25, 0.65)) # a patient's chance to die
hand$patients <- hand$people * hand$ill
hand$deaths <- hand$patients * hand$dies
hand
```

      weight fault people  ill dies patients deaths
    1  usual    no   3600 0.05 0.20      180     36
    2  usual   yes    400 0.50 0.60      200    120
    3  extra    no   3600 0.15 0.25      540    135
    4  extra   yes    400 0.60 0.65      240    156

``` r
sums <- aggregate(cbind(patients, deaths) ~ weight, hand, sum)
sums$risk <- sums$deaths / sums$patients
sums$with_fault <- hand$patients[c(4, 2)] / sums$patients
sums
```

      weight patients deaths      risk with_fault
    1  extra      780    291 0.3730769  0.3076923
    2  usual      380    156 0.4105263  0.5263158

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Of the patients of usual weight,
53 in 100 have the fault, and of those with
extra weight only 31.

Now a computer draws 1,000,000 **simulated** townspeople by the same chances,
including those who never become patients (<a href="#fig-town" class="quarto-xref">Figure 3</a>).

<figure id="fig-town">
<img src="figures/fig-town-1.svg" alt="Four rows, each with a dot for usual weight and a triangle for extra weight. In the whole town the triangle is further right, 20 against 14 deaths in 100. Among all patients it is further left, 37 against 41. Among patients without the fault it is right again, 25 against 20, and among patients with the fault too, 65 against 60." loading="lazy">
<figcaption>Figure 3: 1,000,000 simulated people. Only among all patients taken together does extra weight seem to protect.</figcaption>
</figure>

In the whole town 20 in 100 of those with extra weight
die, against 14 of the others. Among patients it flips
to 37 against
41. Split the patients by the fault, and extra
weight does harm again in both halves.

{{% lectures/takeaway %}}

Choose your rows by an illness, and the causes of that illness are no longer
strangers to each other.

{{% /lectures/takeaway %}}

With the fault written down, comparing within its halves sets us right. Without
it, a table of patients shows nothing amiss.

{{% lectures/deeper %}}
Why the door ties weight to the fault, and how hard it pulls
<!--slot-->

Among patients of one weight <span class="lc-nowrap">\(w\),</span> call the share with the fault <span class="lc-nowrap">\(s_w\).</span>
In the town a share \(q\) has the fault, whatever their weight. Of people of
weight \(w\) with the fault, a share \(a_w\) become patients, and of all people
of that weight, a share \(b_w\) do. Bayes' rule gives

$$s_w = q \, \frac{a_w}{b_w}$$

Extra weight raises \(b_w\) by a larger factor than it raises <span class="lc-nowrap">\(a_w\),</span> so
\(s_w\) is smaller among the heavier patients. In our town the fault adds
\(\Delta = 0.40\) to a patient's risk of death and extra weight adds 0.05.
The gap between heavier and other patients is then

$$\text{gap} = 0.05 + (s_1 - s_0)\, \Delta$$

with 1 for extra weight and 0 for usual weight. Here that is 0.05 plus
(0.308 −
0.526) times 0.40, or
−0.037. The comparison flips when
the second part outweighs the first. How hard must the fault push? Keep every
other number and vary only the chance that the fault brings on heart disease.

{{% lectures/table %}}
<div class="table-scroll">

| Chance of disease with the fault | Gap among patients (points) |
|---------------------------------:|----------------------------:|
|                        10 in 100 |                         2.9 |
|                        25 in 100 |                        -1.1 |
|                        50 in 100 |                        -3.7 |
|                        80 in 100 |                        -4.6 |

</div>
<!--slot-->
Deaths with extra weight minus deaths at usual weight, per 100 patients. Invented town.
{{% /lectures/table %}}

A weak fault shrinks the harm, and a strong one turns it over. Ours is very
strong, on purpose: without it the chance is 5 in 100. So the town shows that
this door can reverse a comparison, and not how often or how far it does so in
real patients.

The same structure goes by **index event bias** when the door is a first event
and the study asks what brings the second.

{{% lectures/code %}}

``` r
gap_at <- function(ill_fault) { # at usual weight
  ill <- c(0.05, ill_fault, 0.15, ill_fault + 0.10)
  patients <- hand$people * ill
  by <- function(x) tapply(x, hand$weight, sum)
  risk <- by(patients * hand$dies) / by(patients)
  100 * (risk[["extra"]] - risk[["usual"]])
}
chance <- c(0.10, 0.25, 0.50, 0.80)
pull <- data.frame(chance, gap = sapply(chance, gap_at))
pull
```

      chance       gap
    1   0.10  2.888563
    2   0.25 -1.050420
    3   0.50 -3.744939
    4   0.80 -4.600000

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
node <- data.frame(x = c(0.15, 1.85, 1, 1), y = c(3, 3, 2, 0.7),
  label = c("Extra\nweight", "Another\ncause",
            "Heart disease:\nin the table", "Death"))
arrow_to <- data.frame(
  x = c(0.35, 1.65, 1, 0.05, 1.95),
  y = c(2.7, 2.7, 1.7, 2.65, 2.65),
  xend = c(0.75, 1.25, 1, 0.78, 1.22),
  yend = c(2.35, 2.35, 0.95, 0.68, 0.68))
tip <- arrow(length = unit(0.25, "cm"), type = "closed")
ggplot(node, aes(x, y)) +
  geom_segment(data = arrow_to, aes(xend = xend, yend = yend),
               arrow = tip, linewidth = 0.7) +
  annotate("rect", xmin = 0.57, xmax = 1.43, ymin = 1.68,
           ymax = 2.32, fill = NA, colour = "#8a4b00",
           linewidth = 1.2) +
  geom_text(aes(label = label), lineheight = 0.95) +
  coord_cartesian(xlim = c(-0.15, 2.15), ylim = c(0.5, 3.3)) +
  theme(axis.text = element_blank(), axis.title = element_blank(),
        panel.grid.major = element_blank())
```

{{% lectures/then %}}
Do the heavier patients die less in the invented town?
{{% /lectures/then %}}

``` r
set.seed(30) # an invented town, drawn at random
n <- 1000000
town <- data.frame(extra = rbinom(n, 1, 0.5),
                   fault = rbinom(n, 1, 0.1))
kind <- 1 + town$extra + 2 * town$fault
town$patient <- rbinom(n, 1, c(0.05, 0.15, 0.50, 0.60)[kind])
risk <- 0.10 + 0.05 * town$extra + 0.20 * town$fault +
  town$patient * (0.10 + 0.20 * town$fault)
town$died <- rbinom(n, 1, risk)

share <- function(d) tapply(d$died, d$extra, mean)
ill <- town[town$patient == 1, ]
found <- rbind(town = share(town), patients = share(ill),
               no_fault = share(ill[ill$fault == 0, ]),
               fault = share(ill[ill$fault == 1, ]))
round(100 * found, 1)
```

                0    1
    town     14.0 20.1
    patients 41.0 37.1
    no_fault 20.1 24.7
    fault    59.9 64.7

``` r
rows <- c("Whole town", "All patients",
          "Patients,\nno fault", "Patients,\nwith fault")
two <- c("Usual weight", "Extra weight")
dots <- data.frame(
  who = factor(rep(rows, 2), rev(rows)),
  weight = factor(rep(two, each = 4), two),
  died = 100 * c(found[, "0"], found[, "1"]))
ggplot(dots, aes(died, who)) +
  geom_line(aes(group = who), colour = "grey60") +
  geom_point(aes(colour = weight, shape = weight), size = 4) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(limits = c(0, 70)) +
  labs(x = "Died, in every 100", y = NULL, colour = NULL,
       shape = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
Why the door ties weight to the fault, and how hard it pulls
{{% /lectures/then %}}
{{% /lectures/code %}}

## Three suspects in the real file

Back to the real records.

**Smoking** raises the risk of heart disease and of death, and smokers tend to be
lighter. It is one of the other causes, and it is written down.

Among heart patients of normal weight, 41 in
100 smoked at the time, against 21 of the
obese. Without heart disease the figures are
29 and
16. The gap is wider among patients, as a door
would make it, though by an uncertain 7 points
(−3 to 17). Hold smoking
equal, and both ratios move towards 1.

**Illness that lowers weight.** Many illnesses make people thinner before they
kill, a case of **reverse causation**. As a rough check we leave out everybody
who died in the first four years. The ratios barely move, but an illness can wear
somebody down for longer, and we have only one weighing.

<figure id="fig-checks">
<img src="figures/fig-checks-1.svg" alt="Hazard ratios for overweight and obese heart patients under four analyses. Age and sex equal: 0.78 and 0.83. Smoking equal too: 0.88 and 0.93. Never smokers only: 0.91 and 1.16, with very wide bars. First four years left out: 0.80 and 0.85. Every bar crosses 1." loading="lazy">
<figcaption>Figure 4: Heart patients, against normal weight, four ways. Few never smoked, so those bars are long.</figcaption>
</figure>

**People who never reached the table.** To be in the survey, somebody had to be
alive and able to take part. If weight changes who survives a first heart attack,
that is a second door ([The People We Never
Met](/lectures/survival-analysis/truncation/)).

{{% lectures/table %}}
<div class="table-scroll">

| Explanation               | What we could try          | What it settles  |
|---------------------------|----------------------------|------------------|
| Smoking                   | hold it equal              | may explain part |
| Illness lowers weight     | drop early deaths          | not ruled out    |
| The door of heart disease | nothing: causes unrecorded | not ruled out    |
| Only survivors seen       | nothing: others absent     | not ruled out    |
| Weight protects the ill   | nothing decisive           | not shown        |

</div>
<!--slot-->
What these records can and cannot decide.
{{% /lectures/table %}}

Researchers disagree too. Preston and Stokes, using the same national survey in
people with diabetes or blood sugar close to it, found no paradox among those who
never smoked, and put it down to smoking. Others, from a model with
realistic numbers, judged that choosing by disease can explain part of the
paradox but is unlikely to be the main reason a harm looks reversed.[^3]

{{% lectures/takeaway %}}

Nothing here shows that extra weight protects anybody, or says what anybody
should weigh.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
The models behind the ratios, and their limits
<!--slot-->

Each ratio comes from a Cox model of time from the examination to death from any
cause. Age enters as a straight line, sex as a switch, BMI range as two switches
against normal weight. The analyses do not use the survey's weights, so they
speak of these people and not of all US adults.

Are heart patients really different from the rest? Testing each group against 1
does not answer that. The test of an **interaction** asks whether the BMI ratios
differ between the two groups.

If the ratios were the same in both groups, a difference at least this large
would turn up in about 71 studies in 100
(p = 0.71). The paradox here is a hint, not a finding.

Each model takes it that a ratio holds steady over the years. For BMI range
nothing speaks against that: if it did hold, a drift at least as large as the
one seen would turn up in about 96 studies in 100
(p = 0.96). For age it fits badly, since a drift that large
would turn up in fewer than 1 study in 100 if it held
(p = 0.006), and the straight line for age is a simplification.
Comparing people only with others of the same year of age, which needs neither,
gives 0.75 and 0.80.

Leaving out early deaths selects rows too, by survival, so read it as a probe and
not as a repair. To do better on reverse causation one needs body weight measured from years
before the illness, which this file lacks.

{{% lectures/code %}}

``` r
one <- coxph(Surv(months, died) ~
               size + (age + sex) * heart, sized)
both <- coxph(Surv(months, died) ~
                (size + age + sex) * heart, sized)
test <- anova(one, both)
test
```

    Analysis of Deviance Table
     Cox model: response is  Surv(months, died)
     Model 1: ~ size + (age + sex) * heart
     Model 2: ~ (size + age + sex) * heart
      loglik  Chisq Df Pr(>|Chi|)
    1 -13469                     
    2 -13469 0.6872  2     0.7092

``` r
# does the ratio hold steady over the years?
steady <- cox.zph(coxph(Surv(months, died) ~ size + age + sex,
                        patients))
steady
```

            chisq df      p
    size   0.0847  2 0.9585
    age    7.6304  1 0.0057
    sex    0.3901  1 0.5322
    GLOBAL 8.5224  4 0.0742

``` r
# let each year of age have its own risk, without a line
ratios(patients, Surv(months, died) ~ size + strata(age) + sex)
```

            size     ratio       low     high
    1 Overweight 0.7537442 0.5446606 1.043090
    2      Obese 0.7961125 0.5871442 1.079454

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
now <- function(d) {
  tapply(d$smoking == "current", d$size, mean)
}
smokes <- rbind(patients = now(patients), others = now(free))
round(100 * smokes)
```

             normal over obese
    patients     41   21    21
    others       29   19    16

``` r
gap <- smokes[, "normal"] - smokes[, "obese"]
se <- sqrt(sum(sapply(list(patients, free), function(d) {
  p <- now(d)[c("normal", "obese")]
  sum(p * (1 - p) / table(d$size)[c("normal", "obese")])
})))
wider <- unname(gap["patients"] - gap["others"])
wider + c(0, -1.96, 1.96) * se
```

    [1]  0.0700955 -0.0279753  0.1681663

``` r
smoke_too <- ratios(patients, Surv(months, died) ~
                      size + age + sex + smoking)
never_patients <- ratios(patients[patients$smoking == "never", ])
later <- ratios(patients[patients$months > 48, ])
smoke_too
```

            size     ratio       low     high
    1 Overweight 0.8834693 0.6439613 1.212057
    2      Obese 0.9253732 0.6889780 1.242878

``` r
never_patients
```

            size    ratio       low     high
    1 Overweight 0.910780 0.4359031 1.902992
    2      Obese 1.160576 0.5798211 2.323022

``` r
later
```

            size     ratio       low     high
    1 Overweight 0.7985914 0.5501916 1.159138
    2      Obese 0.8539819 0.6014434 1.212558

``` r
ways <- c("Age and sex\nheld equal", "Smoking held\nequal too",
          "Never smokers\nonly", "First 4 years\nleft out")
checks <- cbind(rbind(plain, smoke_too, never_patients, later),
                way = factor(rep(ways, each = 2), rev(ways)))
checks$size <- factor(checks$size, c("Overweight", "Obese"))
apart <- position_dodge(width = -0.5)
ggplot(checks, aes(ratio, way, colour = size, shape = size)) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_linerange(aes(xmin = low, xmax = high), position = apart,
                 linewidth = 0.9) +
  geom_point(position = apart, size = 3.5) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_log10(breaks = c(0.5, 0.7, 1, 1.4, 2)) +
  labs(x = "Hazard ratio", y = NULL, colour = NULL,
       shape = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
The models behind the ratios, and their limits
{{% /lectures/then %}}
{{% /lectures/code %}}

## Rows also go missing along the way

"Fine," says the doctor. "I will follow my own patients from the start and
choose nobody." That closes the front door. There is one at the back, because
patients stop coming. For times until an event,
[When Does the Clock Start?](/lectures/survival-analysis/time-zero/) calls the trouble
**informative censoring**.

We **simulate** a programme of weekly visits, given to half of our invented heart
patients by lot. It does nothing at all. Within a year, 10 in 100 mildly ill
patients and 40 in 100 severely ill ones are back in hospital, with it or
without. But weekly visits are hard on the very ill. Only half of them stay in
the programme, while 9 in 10 of everybody else stay in touch, and we learn what
happened only to those who stayed. The lot made the groups alike, and leaving
unmakes them. Being still on the books is a collider of programme and illness.

The repair is to let those who stayed speak for those like them who left. If only
half of a kind remain, each of them counts twice.

{{% lectures/walkthrough id="2" %}}
What would the stayers say if nobody had left?
<!--slot-->

1.  Take 1,000 patients in each group, half severely ill. In the
    programme 450 mild and 250 severe cases stay. In
    usual care 450 and 450 do.

2.  Among the stayers, count who was back in hospital.

    programme: 45 + 100 of
    700, or 20.7 in 100

    usual care: 45 + 180 of
    900, or 25.0 in 100

3.  Only half of the programme's severe cases stayed, so each stands for
    two. Each mild one stands for 1.11.

4.  Count the programme's returns again with these weights.

    45 × 1.11 +
    100 × 2 =
    250 of 1,000

{{% lectures/result %}}

Weighted, both groups come back at 25 in 100. The
programme's apparent success was made by those who left.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$w = \frac{1}{\Pr(\text{stayed} \mid \text{group, illness})}$$

\(w\) is the number of starters that one stayer stands for.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
few <- data.frame(
  arm = c("programme", "programme", "usual", "usual"),
  illness = c("mild", "severe", "mild", "severe"),
  started = 500, stay = c(0.9, 0.5, 0.9, 0.9),
  risk = c(0.1, 0.4, 0.1, 0.4))
few$stayed <- few$started * few$stay
few$back <- few$stayed * few$risk
few$weight <- few$started / few$stayed
few
```

            arm illness started stay risk stayed back   weight
    1 programme    mild     500  0.9  0.1    450   45 1.111111
    2 programme  severe     500  0.5  0.4    250  100 2.000000
    3     usual    mild     500  0.9  0.1    450   45 1.111111
    4     usual  severe     500  0.9  0.4    450  180 1.111111

``` r
by_arm <- function(x) tapply(x, few$arm, sum)
seen <- by_arm(few$back) / by_arm(few$stayed)
fixed <- by_arm(few$back * few$weight) /
  by_arm(few$stayed * few$weight)
rbind(seen, fixed)
```

          programme usual
    seen  0.2071429  0.25
    fixed 0.2500000  0.25

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

These are **inverse probability weights**, cousins of the ones that made quitters
and smokers alike in [If They Had Not Quit](/lectures/statistics/causal/).[^4]

Now a computer draws 10,000 patients one by one, and the shares who stayed
are read from the data. Among those still in
touch, 36 in 100 of the programme's patients are severely
ill, against 50 in usual care.

{{% lectures/keynumber %}}
4.1 points
<!--slot-->

fewer returns to hospital per 100 for a programme that does nothing, counted
among the simulated patients who stayed.

{{% /lectures/keynumber %}}

The interval runs from 2.1 to
5.9 points fewer, so it looks like a solid
success (<a href="#fig-loss" class="quarto-xref">Figure 5</a>).

<figure id="fig-loss">
<img src="figures/fig-loss-1.svg" alt="Three estimates of the difference in returns to hospital per 100 patients. Everybody who started: -0.7. Only those who stayed: -4.1, with a bar well to the left of zero. Stayers with weights: 0.2, with a bar that covers zero." loading="lazy">
<figcaption>Figure 5: 10,000 simulated patients. The truth is no difference (dashed line). Bars are 95% intervals. Only a simulation sees the top row.</figcaption>
</figure>

With weights the gap is 0.2 points
(−1.7 to
2.2), back where the truth is.

Weights can use only what is written down. In a second simulation, patients in
the programme drop out when they feel a bad turn coming, and nobody notes it.
There the weighted gap is −8.1 points, although
the programme does nothing. Nothing in the file says which world we are in, so a
clinic does better to find out what became of those who left.

{{% lectures/deeper %}}
Weights against loss: the recipe, its check and its limits
<!--slot-->

When more is known about each patient than mild or severe, the chance of staying
comes from a model. Here a logistic regression on the programme, the illness and their
interaction gives the same weights as the shares.

For the weighted answer to be right, three things must hold. Among patients alike
in what we know, those who left would have fared like those who stayed. Every
kind of patient has some chance of staying, since nobody can speak for a kind
with no one left. And the model for staying is right. The first cannot be checked
from the data.

Take the interval from a bootstrap that repeats the whole recipe, weights
included, as above. Look at the largest weights before trusting a result, because
one person counting for forty makes it shaky
([Nobody to Compare With](/lectures/causal-inference/overlap/)). When people leave at
different times, the weights are computed anew for each period and
multiplied.[^5] The same device returns, visit after visit, in
[The Doctor Reacts](/lectures/causal-inference/time-varying/).

For what may have happened to leavers who differ in ways nobody recorded, try
several guesses and see which would change the decision, as
[What the Blanks Know](/lectures/statistics/missing/) does for missing values.

{{% lectures/code %}}

``` r
fit <- glm(stayed ~ programme * severe, binomial, data = trial)
kept <- trial$stayed == 1
w <- 1 / fitted(fit)[kept]
round(100 * tapply(trial$back[kept] * w, trial$programme[kept],
                   sum) /
        tapply(w, trial$programme[kept], sum), 1)
```

       0    1 
    25.3 25.5 

``` r
# the weighted crowd is as large as the one that started
round(c(started = m, weighted = sum(w)))
```

     started weighted 
       10000    10000 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(8) # invented patients again
m <- 10000
trial <- data.frame(programme = rbinom(m, 1, 0.5),  # by lot
                    severe = rbinom(m, 1, 0.5))
trial$back <- rbinom(m, 1, ifelse(trial$severe == 1, 0.4, 0.1))
chance <- ifelse(trial$programme & trial$severe, 0.5, 0.9)
trial$stayed <- rbinom(m, 1, chance)

# programme minus usual care, three ways
compare <- function(d) {
  stay <- ave(d$stayed, d$programme, d$severe) # share who stayed
  apart <- function(who, w) {
    a <- who & d$programme == 1
    b <- who & d$programme == 0
    weighted.mean(d$back[a], w[a]) -
      weighted.mean(d$back[b], w[b])
  }
  one <- rep(1, nrow(d))
  kept <- d$stayed == 1
  c(everybody = apart(one == 1, one),
    stayers = apart(kept, one),
    weighted = apart(kept, 1 / stay))
}
est <- compare(trial)
boot <- replicate(1000, {
  compare(trial[sample(m, replace = TRUE), ])
})
ends <- apply(boot, 1, quantile, c(0.025, 0.975))
round(100 * rbind(est, ends), 1)
```

          everybody stayers weighted
    est        -0.7    -4.1      0.2
    2.5%       -2.4    -5.9     -1.7
    97.5%       1.0    -2.1      2.2

``` r
looks <- c("Everybody\nwho started", "Only those\nwho stayed",
           "Stayers,\nweighted")
loss <- data.frame(look = factor(looks, rev(looks)),
                   est = 100 * est, low = 100 * ends[1, ],
                   high = 100 * ends[2, ])
ggplot(loss, aes(est, look)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_segment(aes(x = low, xend = high, yend = look),
               linewidth = 1, colour = "#0f7981") +
  geom_point(size = 3.5, colour = "#0f7981") +
  labs(x = "Difference per 100 patients", y = NULL)
```

``` r
set.seed(10)
# now those heading back to hospital also tend to drop out
other <- trial
chance <- ifelse(other$programme == 1,
                 ifelse(other$back == 1, 0.5, 0.8), 0.9)
other$stayed <- rbinom(m, 1, chance)
round(100 * compare(other), 1)
```

    everybody   stayers  weighted 
         -0.7      -8.7      -8.1 

{{% lectures/then %}}
Weights against loss: the recipe, its check and its limits
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we tell the doctor

> In these records, heart patients who were overweight or obese died no more
> often than those of normal weight, and perhaps less, a gap that chance alone
> could give. Smoking may explain part. Keeping only heart patients can create
> such a pattern, and the file cannot say how much. None of this changes what a
> patient should be told about weight. In our own follow-up, we will record who
> stops coming, and why.

"So every row can be true," says the doctor, "and the table can still mislead."
"Ask how a person got into it," says the statistician, "and how one could get
out."

The rows are honest, the groups still differ, and the doctor has one more wish.
"For each treated patient, find me an untreated one who is the same in all we
know." Can we find each patient's double? That is
[Twins on Paper](/lectures/causal-inference/matching/).[^6]

[^1]: Preston, S. H., & Stokes, A. (2014). Obesity paradox: conditioning on
    disease enhances biases in estimating the mortality risks of obesity.
    *Epidemiology*, 25(3), 454-461.
    <https://doi.org/10.1097/EDE.0000000000000075>

[^2]: Hernán, M. A., Hernández-Díaz, S., & Robins, J. M. (2004). A
    structural approach to selection bias. *Epidemiology*, 15(5), 615-625.
    <https://doi.org/10.1097/01.ede.0000135174.63482.43>

[^3]: Sperrin, M., Candlish, J., Badrick, E., Renehan, A., & Buchan, I.
    (2016). Collider bias is only a partial explanation for the obesity paradox.
    *Epidemiology*, 27(4), 525-530.
    <https://doi.org/10.1097/EDE.0000000000000493>

[^4]: Howe, C. J., Cole, S. R., Lau, B., Napravnik, S., & Eron, J. J. (2016).
    Selection bias due to loss to follow up in cohort studies. *Epidemiology*,
    27(1), 91-97. <https://doi.org/10.1097/EDE.0000000000000409>

[^5]: Robins, J. M., & Finkelstein, D. M. (2000). Correcting for
    noncompliance and dependent censoring in an AIDS clinical trial with inverse
    probability of censoring weighted (IPCW) log-rank tests. *Biometrics*,
    56(3), 779-788. <https://doi.org/10.1111/j.0006-341X.2000.00779.x>

[^6]: For more on selection bias, see chapter 8 of Hernán, M. A., & Robins, J.
    M. *Causal Inference: What If*. <https://miguelhernan.org/whatifbook>
