---
title: Ten Analysts, Ten Answers
description: >-
  Ten colleagues get one file and one question, and send back ten different
  answers, none of them a sum gone wrong. The last chapter shows how to agree on
  the question, plan, report how far other choices move the answer, and find the
  chapter for each trouble.
date: 2021-03-27T00:00:00.000Z
weight: 220
tags:
  - study-design
  - reproducibility
  - epidemiology
  - r
math: true
params:
  kind: lecture
---


"We have so many tools now," says the doctor. "Who decides which one?"

At the heart clinic [our report on 303 heart
patients](/lectures/statistics/variation/) still has four words in its margin,
"How do you know?". The statistician upstairs wrote them and will not pass the
report until they are answered. First, though, the doctor's question gets a
test.

The doctor gives a second file to ten colleagues with one question, "Does high
blood pressure shorten life?" It holds 9,218 US adults aged 40 to
79, examined from 2005 to 2010 and followed to the end of 2019, of whom
1,712 died.[^1] They are real people, though they do not
stand for all US adults or for the doctor's patients.

Ten answers come back. Each is a **hazard ratio**, which says how many times as
fast death came among people with high blood pressure as among those without. At 1
there is no difference. The lowest answer is 1.08 and the
highest is 2.45.

"Somebody cannot count," says the doctor.

"Were they all asked the same thing?" says the statistician.

The ten colleagues are invented, and all ten answers are our own analyses of that
file.

{{% lectures/code %}}

``` r
library(survival)
library(splines)
library(ggplot2)
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
cohort$high <- with(cohort, sbp >= 140 | dbp >= 90 | treated == 1)
cohort$years <- cohort$months / 12 # time watched
blank <- with(cohort, is.na(income) | is.na(bmi) |
                is.na(diabetes) | smoking == "")
full <- cohort[!blank, ] # everybody with every answer
full$smoking <- factor(full$smoking,
                       c("never", "former", "current"))
c(all = nrow(cohort), every_answer = nrow(full))
```

             all every_answer 
            9218         8357 

``` r
planned <- Surv(years, died) ~ high + age + sex + smoking +
  bmi + diabetes + income
road <- function(label, kind, data = full, formula = planned) {
  fit <- coxph(formula, data = data)
  ci <- exp(confint(fit)["highTRUE", ])
  data.frame(label, kind, hr = exp(coef(fit)[["highTRUE"]]),
             low = ci[[1]], up = ci[[2]],
             people = fit$n, deaths = fit$nevent)
}
# keep those who did not state an income
any_income <- cohort[with(cohort, !is.na(bmi) &
                !is.na(diabetes) & smoking != ""), ]
any_income$smoking <- factor(any_income$smoking,
                             levels(full$smoking))
same <- "The planned question"
other <- "Another question"
roads <- rbind(
  road("As planned", same),
  road("Age and weight\nas curves", same, formula = update(
    planned, . ~ . - age - bmi + ns(age, 4) + ns(bmi, 4))),
  road("Income not\nheld equal", same, any_income,
       update(planned, . ~ . - income)),
  road("Weight and diabetes\nnot held equal", same,
       formula = update(planned, . ~ . - bmi - diabetes)),
  road("First two years\nleft out", same,
       full[full$months > 24, ]),
  road("Only age and sex\nheld equal", same, cohort,
       Surv(years, died) ~ high + age + sex),
  road("Nothing\nheld equal", other, cohort,
       Surv(years, died) ~ high),
  road("Heart deaths\nonly", other,
       transform(full, died = heart_death)),
  road("High from\n130/80", other, transform(full,
       high = sbp >= 130 | dbp >= 80 | treated == 1)),
  road("Nobody on\nmedicine for it", other,
       full[full$treated == 0, ]))
tidy <- transform(roads, label = gsub("\n", " ", label))
print(tidy[, -2], digits = 3, row.names = FALSE)
```

                                  label   hr   low   up people deaths
                             As planned 1.28 1.142 1.44   8357   1525
               Age and weight as curves 1.31 1.170 1.47   8357   1525
                  Income not held equal 1.31 1.173 1.46   9099   1647
     Weight and diabetes not held equal 1.37 1.228 1.54   8357   1525
               First two years left out 1.27 1.122 1.43   8176   1344
            Only age and sex held equal 1.40 1.263 1.56   9218   1712
                     Nothing held equal 2.45 2.217 2.72   9218   1712
                      Heart deaths only 1.54 1.187 1.99   8357    333
                       High from 130/80 1.18 1.041 1.34   8357   1525
              Nobody on medicine for it 1.08 0.911 1.28   5276    689

{{% /lectures/code %}}

## Nobody cheated

In one real study, 29 teams got the same data and one question, whether football
referees give more red cards to players with darker skin. Their
**odds ratios** (how many times the odds of a red card, 1 meaning no difference)
ran from 0.89 to 2.93. Twenty teams found a "statistically significant" link and
nine did not.[^2] In another study, 70 teams analysed the same brain
scans to test the same nine hypotheses. No two worked the same way, and their
results varied considerably.[^3]

A question of one sentence leaves many choices open, and each team has to make
them.

## A vote will not help

The doctor wants the correct answer, and there is none to mark the ten against.
"Then take the middle one, 1.31," says the doctor.

"The middle of ten answers to how many questions?" says the statistician. As with
the [three typical times](/lectures/statistics/estimation/), a vote cannot choose
between answers that were not given the same job.

So we ask what each colleague did. One compared the groups just as they were, and
one counted only heart deaths. One called 130/80 "high". One left out everybody on
blood pressure medicine. Those four had answered other questions.

The other six kept to the doctor's question, and they still differ, from
1.27 to
1.40. Agreeing on the question removes the
first kind of difference. The second kind stays, and a report has to show it.

## Five parts of a question

The thing you want to know is called the **estimand**, as in
[The Best Guess](/lectures/statistics/estimation/). For a question about patients
it has five parts, and changing any one of them changes the question.

{{% lectures/table %}}
<div class="table-scroll">

| Part | Our choice |
|:-----------------------|:-----------------------------------------------|
| Who | these adults, 40 to 79 when examined |
| What against what | high pressure (140/90 mm Hg or more, or medicine for it) against neither |
| Which outcome | death from any cause |
| When | from the examination to the end of 2019 |
| Which number | hazard ratio between people otherwise alike |

</div>
<!--slot-->
The question, spelled out.
{{% /lectures/table %}}

"I asked whether it *shortens* life," says the doctor. That would mean comparing
these people with themselves without high pressure, which watching them cannot do
[by itself](/lectures/statistics/causal/). We can ask something narrower, whether
people with high pressure die sooner than others like them.

"Like them" means alike in age, sex, smoking, body mass index (weight for height),
diabetes and family income. We chose these by
[drawing what leads to what](/lectures/community-epidemiology/confounding/), and no
p-value had a say in it.

{{% lectures/deeper %}}
Estimands, and what happens after the start
<!--slot-->

Guidance for trials, known as ICH E9(R1), builds an estimand from five
**attributes**.[^4] They are close to our five parts.

{{% lectures/table %}}
<div class="table-scroll">

| ICH attribute            | Here                                     |
|:-------------------------|:-----------------------------------------|
| Treatment conditions     | high pressure or not, at the examination |
| Population               | adults like these                        |
| Variable                 | time to death, up to the end of 2019     |
| Intercurrent events      | see below                                |
| Population-level summary | hazard ratio                             |

</div>
<!--slot-->
The five attributes, borrowed for a study that is not a trial.
{{% /lectures/table %}}

An **intercurrent event** happens after the start and changes what an outcome
means. In our cohort, people start medicine, stop it or lose weight after the
examination, and the file does not say who. The guidance names five strategies.

- **Treatment policy:** count the outcome whatever happens afterwards. This is
  what we do, without choosing to: we compare people by their status on one day.
- **Hypothetical:** ask what would have happened had the event not occurred, say
  had nobody started medicine later. We lack the data for that.
- **Composite:** make the event part of the outcome, such as "death or stroke".
- **While on treatment:** count only what happens before the event.
- **Principal stratum:** ask only about those in whom the event would, or would
  not, occur.

The summary is a separate choice. With \(S(t \mid h, z_i)\) the model's chance
that somebody with the other characteristics \(z_i\) of person <span class="lc-nowrap">\(i\),</span> and
pressure status <span class="lc-nowrap">\(h\),</span> is still alive at year <span class="lc-nowrap">\(t\),</span> average over everybody:

$$\bar S_h(t) = \frac{1}{n} \sum_{i=1}^{n} S(t \mid h, z_i)$$

This is [standardisation](/lectures/statistics/causal/). The area under each
curve up to 13 years is the mean number of those years spent alive, and the
difference of the two areas is in years:

$$\Delta = \int_0^{13} \left( \bar S_0(t) - \bar S_1(t) \right) dt$$

A hazard ratio takes proportional hazards for granted. Testing that
[as before](/lectures/statistics/survival/) finds no sign of drift for high pressure
(p = 0.82) and a clear one for age
(p = 0.001). The model curves lean on the
same assumption. With age itself as the clock, which needs no such assumption
about age, the ratio for high pressure is
1.29.

The curves further down are computed by hand from the model. For three people,
that sum agrees with what R's `survival` package says.
The interval for the months comes from redrawing the people 200 times and doing
it all again, as in [the bootstrap](/lectures/statistics/bootstrap/).

{{% lectures/code %}}

``` r
fit <- coxph(planned, data = full)
base <- basehaz(fit, centered = FALSE) # cumulative hazard
three <- full[1:3, ]
x <- model.matrix(delete.response(terms(fit)), three)[, -1]
at10 <- max(base$hazard[base$time <= 10])
clock <- coxph(Surv(age, age + years, died) ~ high + sex +
                 smoking + bmi + diabetes + income, data = full)
rbind(
  by_hand = exp(-at10 * exp(drop(x %*% coef(fit)))),
  survfit = summary(survfit(fit, newdata = three),
                    times = 10)$surv[1, ])
```

                    1         2        4
    by_hand 0.9869169 0.7811048 0.447459
    survfit 0.9869169 0.7811048 0.447459

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## Write the plan before looking

A choice made after seeing the answers can lean towards the one somebody hoped
for. So the choices are written down and dated before anybody touches the outcome,
in a **statistical analysis plan**. Trials have guidance for it,[^5] and we
borrow the habit.

{{% lectures/table %}}
<div class="table-scroll">

| Decision | Our plan |
|:-------------------|:---------------------------------------------------|
| Who is analysed | those with [every answer](/lectures/statistics/missing/); nobody chose [how many](/lectures/statistics/power/) |
| The model | [Cox](/lectures/statistics/survival/), which can use the people still alive |
| Held equal | chosen from what we know, with no [computer search](/lectures/statistics/selection/) |
| Age and weight | numbers, [never cut in two](/lectures/statistics/curves/); straight lines first |
| Other analyses | named beforehand, and all of them shown |
| Not claimed | that [lowering pressure](/lectures/statistics/causal/) would save anybody |

</div>
<!--slot-->
Our plan, and where each line is explained.
{{% /lectures/table %}}

Ours was not written in time. We had already seen the main answer,
[printed elsewhere in these lectures](/lectures/community-epidemiology/confounding/),
so our analysis is **exploratory** and the report has to say so.

## Look at the data, not the answer

Before the analysis comes **initial data analysis**, a look at blanks, odd values
and who drops out. It stays away from how any of these goes with death.[^6]

{{% lectures/walkthrough id="1" %}}
Who is left to answer the question?
<!--slot-->

1.  Count the adults of 40 to 79 in the file.

    9,670

2.  Take off those with no blood pressure, or no answer about medicine for it.

    9,670 - 452 = 9,218

3.  Take off those with a blank in income (754), body mass
    index (109), diabetes (6) or smoking
    (4). Some have two, so we count people.

    9,218 - 861 = 8,357

{{% lectures/result %}}

The plan can use 8,357 people. About
9 in 100 drop out, most over income.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

A few values are odd. A body mass index above 70 turns up in
3 people, and the lowest diastolic (lower)
pressure is 18 mm Hg. We keep them and
[say so](/lectures/statistics/diagnostics/). The most useful find concerns the word
"high" (<a href="#fig-made" class="quarto-xref">Figure 1</a>).

<figure id="fig-made">
<img src="figures/fig-made-1.svg" alt="Two histograms of systolic pressure. People on no medicine: most are below 140 mm Hg and not counted as high, those from 140 on are. People on medicine for blood pressure: a similar bell, more than half of it below 140, and all counted as high." loading="lazy">
<figcaption>Figure 1: What we call high. Many on medicine read below 140 on the day and still count. US adults.</figcaption>
</figure>

Of the 4,484 people we call high,
2,222, about half, read below 140/90 that day
because they take medicine. So "high" mixes pressure that is high now with
pressure that was high before. We learnt this without counting a single death.

{{% lectures/code %}}

``` r
everybody <- nrow(read.csv("../../data/cohort.csv"))
gaps <- with(cohort, c(income = sum(is.na(income)),
                       bmi = sum(is.na(bmi)),
                       diabetes = sum(is.na(diabetes)),
                       smoking = sum(smoking == "")))
gaps
```

      income      bmi diabetes  smoking 
         754      109        6        4 

``` r
c(in_file = everybody, pressure_known = nrow(cohort),
  left_out = sum(blank), analysed = nrow(full))
```

           in_file pressure_known       left_out       analysed 
              9670           9218            861           8357 

``` r
c(bmi_over_70 = sum(cohort$bmi > 70, na.rm = TRUE),
  lowest_dbp = min(cohort$dbp))
```

    bmi_over_70  lowest_dbp 
              3          18 

``` r
on <- factor(cohort$treated, 0:1,
             c("No medicine for it", "On medicine for it"))
word <- ifelse(cohort$high, "Counted as high", "Not high")
ggplot(data.frame(sbp = cohort$sbp, on, word),
       aes(sbp, fill = word)) +
  geom_histogram(binwidth = 5, boundary = 140) +
  geom_vline(xintercept = 140, linetype = "dashed") +
  facet_wrap(~on, ncol = 1) +
  coord_cartesian(xlim = c(85, 200)) +
  scale_fill_manual(values = c("#0f7981", "#c4c8cc")) +
  labs(x = "Upper pressure (mm Hg)", y = "People", fill = NULL)
```

``` r
below <- with(cohort, sbp < 140 & dbp < 90)
c(high = sum(cohort$high),
  on_medicine_below = sum(below & cohort$treated == 1))
```

                 high on_medicine_below 
                 4484              2222 

{{% /lectures/code %}}

## One main answer

The planned analysis uses 8,357 people, of whom
1,525 died.

{{% lectures/keynumber %}}
1.28
<!--slot-->

times as fast came death to people with high blood pressure as to others alike in
age, sex, smoking, body mass index, diabetes and income (95% confidence interval
1.14 to 1.44).

{{% /lectures/keynumber %}}

A hazard ratio holds no years. To get years, the model pictures everybody twice,
once with high pressure and once without, with all else unchanged, and takes the
average of each.

<figure id="fig-alive">
<img src="figures/fig-alive-1.svg" alt="Two panels of survival curves over 13 years. As they were, the curve with high pressure falls to about 71 in 100 and the one without to about 87. For people alike in the rest, according to the model, the two curves lie close together, ending near 78 and 82." loading="lazy">
<figcaption>Figure 2: Most of the gap between the groups goes with age and the rest. Share still alive; the axis starts at 60%.</figcaption>
</figure>

Taking people as they were, an estimated
87 in 100 without high
pressure and 71 with it
were alive after 13 years (<a href="#fig-alive" class="quarto-xref">Figure 2</a>). For people alike in the rest, the model
says 82 and
78. That comes to about
3 months less of life in the first 13 years, with plausible values from
2 to 4 months (a 95% confidence
interval). It is a comparison between people, and what treatment would give back is
another matter.

{{% lectures/code %}}

``` r
alike <- function(value, fit, data) {
  data$high <- value # give everybody the same pressure status
  base <- basehaz(fit, centered = FALSE)
  base <- base[base$time <= 13, ]
  x <- model.matrix(delete.response(terms(fit)), data)[, -1]
  score <- exp(drop(x %*% coef(fit)))
  data.frame(
    years = c(0, base$time),
    alive = c(1, sapply(base$hazard,
                        function(h) mean(exp(-h * score)))))
}
# months of the first 13 years that are lost, on average
lost_months <- function(fit, data) {
  area <- function(curve) {
    sum(diff(c(curve$years, 13)) * curve$alive)
  }
  12 * (area(alike(FALSE, fit, data)) -
          area(alike(TRUE, fit, data)))
}
fit <- coxph(planned, data = full)
lost <- lost_months(fit, full)
lost
```

    [1] 2.85591

``` r
set.seed(1)
redrawn <- replicate(200, {
  again <- full[sample(nrow(full), replace = TRUE), ]
  lost_months(coxph(planned, data = again, model = TRUE), again)
})
range_lost <- quantile(redrawn, c(0.025, 0.975))
range_lost
```

        2.5%    97.5% 
    1.624454 4.232386 

``` r
km <- survfit(Surv(years, died) ~ high, data = full)
seen <- data.frame(years = km$time, alive = km$surv,
                   high = rep(c(FALSE, TRUE), km$strata))
model <- rbind(
  data.frame(alike(FALSE, fit, full), high = FALSE),
  data.frame(alike(TRUE, fit, full), high = TRUE))
both <- rbind(
  data.frame(seen[seen$years <= 13, ], view = "As they were"),
  data.frame(model, view = "Alike in the rest (model)"))
at13 <- aggregate(alive ~ high + view, data = both, FUN = min)
at13
```

       high                      view     alive
    1 FALSE Alike in the rest (model) 0.8168011
    2  TRUE Alike in the rest (model) 0.7785134
    3 FALSE              As they were 0.8672280
    4  TRUE              As they were 0.7120724

``` r
views <- c("As they were", "Alike in the rest (model)")
both$view <- factor(both$view, views)
at13$view <- factor(at13$view, views)
both$group <- at13$group <- NULL
status <- c("No high pressure", "High pressure")
both$status <- factor(status[1 + both$high], status)
at13$status <- factor(status[1 + at13$high], status)
ggplot(both, aes(years, alive, colour = status,
                 linetype = status)) +
  geom_step(linewidth = 1) +
  geom_text(data = at13, aes(x = 13.2,
              label = sprintf("%.0f%%", 100 * alive),
              vjust = ifelse(high, 0.9, 0.1)),
            hjust = 0, show.legend = FALSE) +
  facet_wrap(~view, ncol = 1) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(breaks = 0:6 * 2, limits = c(0, 14.6)) +
  scale_y_continuous(limits = c(0.6, 1),
                     labels = function(a) paste0(100 * a, "%")) +
  labs(x = "Years since the examination", y = NULL,
       colour = NULL, linetype = NULL)
```

{{% /lectures/code %}}

## Where the ten came from

<figure id="fig-roads">
<img src="figures/fig-roads-1.svg" alt="Ten hazard ratios with intervals in two panels. The six that ask the planned question lie close together between about 1.27 and 1.40, all above 1. The four that ask another question spread from about 1.08, with an interval that includes 1, through 1.18 and 1.54 to about 2.45." loading="lazy">
<figcaption>Figure 3: Ten answers from one file, with 95% confidence intervals. One question moves little; another question can move a lot. US adults.</figcaption>
</figure>

The upper panel of <a href="#fig-roads" class="quarto-xref">Figure 3</a> holds choices that another careful person might
make, such as letting age and weight [bend](/lectures/statistics/curves/), or
leaving out deaths in the first two years, in case illness had already changed
those pressures. No interval there reaches 1. These choices leave the direction
alone and move the size a little.

The lower panel changes the question.

- With nothing held equal, we ask who dies sooner among people as they come, and
  the answer is 2.45, much of which is age.
- Counting heart deaths only changes the outcome. The answer is
  1.54, from 333 deaths, so its range is
  wide.
- Calling 130/80 "high" changes what is compared, and gives
  1.18.
- Keeping only people on no medicine changes who is asked about, and gives
  1.08 (0.91 to
  1.28).

The last of these needs care. That its range includes 1 does not show that
untreated high pressure is harmless, and it is no reason to stop a medicine. It
rests on one visit's readings. A review of trials of blood pressure medicines
found that each 10 mm Hg off the upper pressure cut the risk of death by about 13%
in the people studied.[^7]

A choice can also change the question without looking as if it does. High pressure
may have caused some of the heart disease that people already had, so holding that
disease equal would remove part of what we are asking about, and it is not on our
list. Weight and diabetes sit on the border, depending on the
[arrows you draw](/lectures/community-epidemiology/confounding/). A shorter list
also changes what "like them" means.

{{% lectures/deeper %}}
A hundred roads, and why they are not a hundred witnesses
<!--slot-->

Why stop at ten? Cross the choices: three meanings of "high"; three lists held
equal (sex; then also smoking and income; then also weight and diabetes), each
with age as a line or a curve; leaving out nobody, people with heart disease at
the start, or the first two years; and follow-up in full or cut at 9 years. That
makes 108 analyses. Plotted in order of size they form a
**specification curve**.[^8]

<figure id="fig-curve">
<img src="figures/fig-curve-1.svg" alt="A specification curve of 108 hazard ratios with intervals, rising from left to right from about 1.13 to 1.47, all above 1. Those with high as measured, ignoring medicine, sit mostly at the low end, those with 140/90 or medicine mostly at the top." loading="lazy">
<figcaption>Figure 4: 108 analyses, sorted. Most of the spread comes from what is called high.</figcaption>
</figure>

In <a href="#fig-curve" class="quarto-xref">Figure 4</a>, every one
of the 108 intervals lies above 1. They are far from 108
confirmations, for these reasons.

- **The roads share their travellers.** Redraw the people, as in
  [the bootstrap](/lectures/statistics/bootstrap/), and roads rise and fall
  together. Below, the planned road and the one with curves have a correlation of
  almost 1 across redraws. Adding the second tells us next to nothing about
  chance.
- **The list decides the picture.** Offer ten ways to write age instead of two
  and the share of each result changes, with no new fact about anybody.
- **Unlike questions do not average.** The three meanings of "high" are three
  questions, so the middle of the curve answers none of them.
- **Intervals cannot be counted.** Judging the curve as a whole needs its own
  test of all the roads at once, as Simonsohn and colleagues propose.
- **A shared fault survives every road.** One reading of pressure, or a cause
  nobody recorded, is in all 108.

The road that calls 130/80 high moves less closely with the planned one
(correlation 0.8), and it answers something else.
[Would It Happen Again?](/lectures/psychological-statistics/replication/) follows many roads
through one trial.

{{% lectures/code %}}

``` r
meanings <- list(
  "140/90 or medicine" =
    with(full, sbp >= 140 | dbp >= 90 | treated == 1),
  "130/80 or medicine" =
    with(full, sbp >= 130 | dbp >= 80 | treated == 1),
  "140/90 measured" = with(full, sbp >= 140 | dbp >= 90))
equal <- c("sex", "sex + smoking + income",
           "sex + smoking + income + bmi + diabetes")
out <- list(nobody = TRUE, heart = full$heart == 0,
            early = full$months > 24)
grid <- expand.grid(meaning = names(meanings), equal = equal,
  age = c("age", "ns(age, 4)"), out = names(out),
  stop = c(15, 9), stringsAsFactors = FALSE)
one <- function(i) {
  g <- grid[i, ]
  d <- full
  d$high <- meanings[[g$meaning]]
  d <- d[out[[g$out]], ]
  d$died <- d$died == 1 & d$years <= g$stop
  d$years <- pmin(d$years, g$stop)
  f <- paste("Surv(years, died) ~ high +", g$age, "+", g$equal)
  r <- road("", "", d, as.formula(f))
  data.frame(g, r[c("hr", "low", "up")])
}
curve <- do.call(rbind, lapply(seq_len(nrow(grid)), one))
curve <- curve[order(curve$hr), ]
curve$rank <- seq_len(nrow(curve))
aggregate(hr ~ meaning, data = curve,
          FUN = function(h) round(range(h), 2))
```

                 meaning hr.1 hr.2
    1 130/80 or medicine 1.18 1.38
    2    140/90 measured 1.13 1.30
    3 140/90 or medicine 1.27 1.47

``` r
curve$meaning <- factor(curve$meaning, names(meanings))
ggplot(curve, aes(rank, hr, colour = meaning,
                  shape = meaning)) +
  geom_hline(yintercept = 1, colour = "grey50") +
  geom_linerange(aes(ymin = low, ymax = up), alpha = 0.3) +
  geom_point(size = 1.8) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00",
                                 "#161c26")) +
  scale_y_log10(breaks = c(1, 1.2, 1.4, 1.6)) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(x = "Analysis, in order of size", y = "Hazard ratio",
       colour = NULL, shape = NULL)
```

``` r
set.seed(2)
curved <- update(planned,
  . ~ . - age - bmi + ns(age, 4) + ns(bmi, 4))
low130 <- with(full, sbp >= 130 | dbp >= 80 | treated == 1)
pairs <- replicate(100, {
  i <- sample(nrow(full), replace = TRUE)
  d <- full[i, ]
  other_d <- transform(d, high = low130[i])
  c(planned = coef(coxph(planned, d))[["highTRUE"]],
    curves = coef(coxph(curved, d))[["highTRUE"]],
    from130 = coef(coxph(planned, other_d))[["highTRUE"]])
})
round(cor(t(pairs))["planned", ], 3)
```

    planned  curves from130 
      1.000   0.991   0.809 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
plot_roads <- roads
plot_roads$kind <- factor(plot_roads$kind, c(same, other))
ggplot(plot_roads, aes(hr, reorder(label, -hr))) +
  geom_vline(xintercept = 1, colour = "grey50") +
  geom_linerange(aes(xmin = low, xmax = up), linewidth = 1) +
  geom_point(aes(shape = kind, colour = kind), size = 3.5) +
  geom_text(aes(x = up, label = sprintf("%.2f", hr)),
            hjust = -0.2) +
  facet_wrap(~kind, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_log10(limits = c(0.9, 3.4),
                breaks = c(1, 1.5, 2, 2.5)) +
  labs(x = "Hazard ratio (1: no difference)", y = NULL) +
  theme(legend.position = "none",
        axis.text.y = element_text(lineheight = 0.85))
```

{{% lectures/then %}}
A hundred roads, and why they are not a hundred witnesses
{{% /lectures/then %}}
{{% /lectures/code %}}

## Write it so that others can argue

The doctor's draft reads "High blood pressure shortens life (p \< 0.001)." That
p-value says that a gap this large would seldom turn up if there were no
difference and the model were right. It says nothing about size or cause, and a
conclusion should not rest only on passing a threshold.[^9] Reporting guidelines
ask for the estimate with its range, what was held equal, and the other
analyses.[^10]

{{% lectures/walkthrough id="2" %}}
How does one sentence become a report?
<!--slot-->

1.  Say who is compared, US adults with high pressure and without.

2.  Claim only what watching can show, so "died sooner" replaces "shortens life".

3.  Give the number and its range, and count who was lost.

    1.28 (1.14 to
    1.44), 8,357 of
    9,218 people

4.  Say how far other choices move it, and what it does not show.

{{% lectures/result %}}

Among US adults aged 40 to 79, examined from 2005 to 2010, those with high blood
pressure (140/90 mm Hg or more, or medicine for it) died sooner, up to the end
of 2019, than others alike in age, sex, smoking, body mass index, diabetes and
income (hazard ratio 1.28, 95% confidence interval
1.14 to 1.44; 8,357 of
9,218 people had every answer). Five other analyses of this
question gave 1.27 to
1.40. The analysis was planned after the data had been
seen, and does not show that lowering pressure would have saved these people.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

Send the code too.

{{% lectures/takeaway %}}

Ten answers from one file ran from 1.08 to
2.45. Once the question was agreed, the six that answered it
ran only from 1.27 to
1.40, around our main answer of
1.28.

{{% /lectures/takeaway %}}

The same habits work for a study of your own.

{{% lectures/deeper %}}
A plan and a script to copy
<!--slot-->

A short plan for your own study. Write it, date it, and give it to somebody who
will keep it.

1.  **Question:** the five parts, in one sentence.
2.  **Design and data:** where they come from, who could not be in them, how each
    thing was measured.
3.  **Main analysis:** the model, what is held equal and why, the form of each
    measurement.
4.  **Size:** how precise the answer can be, or the
    [power](/lectures/statistics/power/).
5.  **Blanks and odd values:** the rules, before you meet them.
6.  **Assumptions:** how each will be checked, and what you do if it fails.
7.  **Other analyses:** each with its reason, and which of them change the
    question.
8.  **Report:** tables and figures drawn empty.
9.  **Changes:** what was changed later, when and why.

Then one script that starts from the untouched file and ends with every number
in the report. Set a seed before anything random, never edit the source file,
and write down the versions.[^11]

Many kinds of study have a checklist for the report.[^12]

{{% lectures/table %}}
<div class="table-scroll">

| Your study                          | Checklist    |
|:------------------------------------|:-------------|
| People followed or compared, no lot | STROBE       |
| Randomised trial                    | CONSORT 2025 |
| Prediction model                    | TRIPOD+AI    |
| Test against a diagnosis            | STARD 2015   |
| Systematic review                   | PRISMA 2020  |

</div>
<!--slot-->
Find the checklist before you collect, not after you write.
{{% /lectures/table %}}
{{% lectures/code %}}

``` r
R.version.string
```

    [1] "R version 4.3.3 (2024-02-29)"

``` r
packageVersion("survival")
```

    [1] '3.5.8'

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Most troubles met on the way have a chapter of their own.

{{% lectures/deeper %}}
Which chapter for which trouble
<!--slot-->

- Two answers differ: [Two Honest Teams](/lectures/statistics/variation/)
- A coincidence: [The Same Day](/lectures/statistics/probability/)
- All that could happen: [The Shape of Chance](/lectures/statistics/distributions/)
- Mean or median: [The Best Guess](/lectures/statistics/estimation/)
- Fitting a model: [Which World Fits?](/lectures/statistics/likelihood/)
- No formula for an interval:
  [One Sample, a Thousand Times](/lectures/statistics/bootstrap/)
- No formula for a size:
  [Before the First Patient](/lectures/statistics/power/)
- Two questions, one budget:
  [Two Questions, One Trial](/lectures/statistics/design/)
- Another quick look: [Looking Too Often](/lectures/statistics/multiplicity/)
- One model, many tests: [One Model Underneath](/lectures/statistics/linear-model/)
- One odd point:
  [The Country That Bends the Line](/lectures/statistics/diagnostics/)
- A bent truth: [The Line That Saw Nothing](/lectures/statistics/curves/)
- Counts: [One Child, Thirty Others](/lectures/statistics/counts/)
- Which columns: [Does It Work in Budapest?](/lectures/statistics/selection/)
- Blanks: [What the Blanks Know](/lectures/statistics/missing/)
- Noise: [The Ruler That Wobbles](/lectures/statistics/error/)
- Repeated readings:
  [Seven Thousand Answers, Twenty-Five People](/lectures/statistics/dependence/)
- A forecast: [Same as Last Year?](/lectures/statistics/time/)
- Time to an event: [Most Are Still Alive](/lectures/statistics/survival/)
- "What if", without a trial:
  [If They Had Not Quit](/lectures/statistics/causal/)
- What we knew before:
  [What We Believed Before](/lectures/statistics/bayes/)

The STRATOS initiative writes guidance for studies that watch people without
assigning anything.[^13] All chapters are on the
[lectures page](/lectures/).

{{% /lectures/deeper %}}

## One page for upstairs

Now for the margin, and the report's finding that disease is found more often in
patients who get chest pain in an exercise test. Its folder of 303 patients
examined at the Cleveland Clinic in the 1980s holds 302 different ones, one row
appearing twice. The doctor takes a clean page and writes, and you add the
limits before anybody has to ask for them.

> We looked at 302 patients examined for heart disease in
> Cleveland in the 1980s. Disease was found in 77 of
> 100 with chest pain in exercise and 31 of
> 100 without. [Another such group would give other
> figures](/lectures/statistics/variation/). For patients like these,
> [plausible values](/lectures/statistics/likelihood/) for the gap run from
> 35 to 57 patients in 100 (a 95% confidence
> interval). We [counted the patient listed twice
> once](/lectures/statistics/dependence/), and we used the diagnosis repaired,
> because this copy [stores it back to
> front](/lectures/statistics/linear-model/). Nobody [chose how many
> patients](/lectures/statistics/power/) to study, and this was [one comparison
> of many](/lectures/statistics/multiplicity/), not named beforehand. [No lot
> decided](/lectures/statistics/design/) who had pain, so it [cannot show
> a cause](/lectures/statistics/causal/). We [have not tried it
> elsewhere](/lectures/statistics/selection/). It says nothing about [how long
> anybody lived](/lectures/statistics/survival/).

The statistician reads it, uncaps the red pen, holds it over the page for some
time, and puts the cap back.

"Is that a yes?" asks the doctor.

"It is a page I can argue with."

Later the first report turns up on the doctor's desk. Under the four old words in
its margin are four new ones, "Come up for coffee." The doctor reads them, picks up
the page and goes upstairs.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
heart$disease <- heart$target == 0 # the label is reversed
ill <- tapply(heart$disease, heart$exang, sum)
all <- table(heart$exang)
both <- rbind(ill, all, share = round(ill / all, 2))
colnames(both) <- c("no pain", "pain")
both
```

          no pain  pain
    ill     62.00 76.00
    all    203.00 99.00
    share    0.31  0.77

``` r
gap <- prop.test(rev(ill), rev(all))$conf.int
round(100 * as.vector(gap)) # pain minus no pain, in 100
```

    [1] 35 57

{{% /lectures/code %}}

[^1]: National Center for Health Statistics. [National Health and Nutrition
    Examination Survey](https://wwwn.cdc.gov/nchs/nhanes/), 2005 to 2010, with
    its [public linked mortality
    files](https://www.cdc.gov/nchs/linked-data/mortality-files/), in which a few
    details are altered to protect people. For statistics only: never try to find
    out who somebody is.

[^2]: Silberzahn, R., Uhlmann, E. L., Martin, D. P., and others (2018).
    Many analysts, one data set: making transparent how variations in analytic
    choices affect results. *Advances in Methods and Practices in Psychological
    Science*, 1(3), 337-356. <https://doi.org/10.1177/2515245917747646>

[^3]: Botvinik-Nezer, R., Holzmeister, F., Camerer, C. F., and others
    (2020). Variability in the analysis of a single neuroimaging dataset by many
    teams. *Nature*, 582(7810), 84-88.
    <https://doi.org/10.1038/s41586-020-2314-9>

[^4]: International Council for Harmonisation (2019). [Addendum on estimands
    and sensitivity analysis in clinical trials, E9(R1)](https://database.ich.org/sites/default/files/E9-R1_Step4_Guideline_2019_1203.pdf),
    sections A.3.1 to A.3.3.

[^5]: Gamble, C., Krishan, A., Stocken, D., and others (2017). Guidelines
    for the content of statistical analysis plans in clinical trials. *JAMA*,
    318(23), 2337-2343. <https://doi.org/10.1001/jama.2017.18556>

[^6]: Baillie, M., le Cessie, S., Schmidt, C. O., Lusa, L., & Huebner, M.
    (2022). Ten simple rules for initial data analysis. *PLOS Computational
    Biology*, 18(2), e1009819. <https://doi.org/10.1371/journal.pcbi.1009819>

[^7]: Ettehad, D., Emdin, C. A., Kiran, A., and others (2016). Blood
    pressure lowering for prevention of cardiovascular disease and death: a
    systematic review and meta-analysis. *The Lancet*, 387(10022), 957-967.
    <https://doi.org/10.1016/S0140-6736(15)01225-8>

[^8]: Simonsohn, U., Simmons, J. P., & Nelson, L. D. (2020). Specification
    curve analysis. *Nature Human Behaviour*, 4(11), 1208-1214.
    <https://doi.org/10.1038/s41562-020-0912-z>

[^9]: Wasserstein, R. L., & Lazar, N. A. (2016). The ASA statement on
    p-values: context, process, and purpose. *The American Statistician*, 70(2),
    129-133. <https://doi.org/10.1080/00031305.2016.1154108>. What p-values do
    not say is set out in Greenland, S., and others (2016). *European Journal of
    Epidemiology*, 31(4), 337-350. <https://doi.org/10.1007/s10654-016-0149-3>

[^10]: Lang, T. A., & Altman, D. G. (2015). Basic statistical reporting for
    articles published in biomedical journals: the SAMPL guidelines.
    *International Journal of Nursing Studies*, 52(1), 5-9.
    <https://doi.org/10.1016/j.ijnurstu.2014.09.006>. For studies like ours, the
    STROBE statement: von Elm, E., and others (2007). *PLoS Medicine*, 4(10),
    e296. <https://doi.org/10.1371/journal.pmed.0040296>

[^11]: On keeping the source file untouched and the steps in code, see rule
    3 of Baillie and colleagues.

[^12]: STROBE as above. CONSORT 2025:
    <https://doi.org/10.1136/bmj-2024-081123>. TRIPOD+AI:
    <https://doi.org/10.1136/bmj-2023-078378>. STARD 2015:
    <https://doi.org/10.1136/bmj.h5527>. PRISMA 2020:
    <https://doi.org/10.1136/bmj.n71>.

[^13]: Sauerbrei, W., Abrahamowicz, M., Altman, D. G., le Cessie, S., &
    Carpenter, J. (2014). STRengthening Analytical Thinking for Observational
    Studies: the STRATOS initiative. *Statistics in Medicine*, 33(30),
    5413-5432. <https://doi.org/10.1002/sim.6265>
