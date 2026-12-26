---
title: You Cannot Weigh Sadness
description: >-
  Many patients without heart disease still report chest pain, so a psychologist
  joins the team. Before anybody asks them how they feel, we learn to score a
  questionnaire, and find out which answers not to trust.
date: 2026-12-26T00:00:00.000Z
weight: 10
tags:
  - psychology
  - measurement
  - data-cleaning
  - r
math: true
params:
  kind: lecture
---


The doctor has brought you the folder again. It holds the heart patients that
you may know from [Meet the Patients](/lectures/biostatistics/intro/); if not,
all you need is that each row is one patient who was sent for a heart
examination.[^1] One row appears twice, so we keep it once. The column that
gives the diagnosis
[came to us reversed](/lectures/biostatistics/independence/), so we repair it
first.

`cp` is the kind of chest pain a patient reported, and 0 means none. So
125 of the 164 patients without heart disease still
reported chest pain. For 16 of them it was typical angina,
the pain that the textbooks connect with a heart short of blood.

"What else could it be?" says the doctor, who has run out of arteries to look
at. A new colleague pulls up a chair, a psychologist. "Ask them," says the
psychologist. "In numbers," says the doctor.

The folder cannot say why these patients had pain. It records no mood, sleep or
stress. Before the team asks them anything, it has to learn how a feeling
becomes a number. We practise on people who have already answered such
questions: students, far from our clinic.

{{% lectures/code %}}

``` r
heart <- unique(read.csv("../../data/heart.csv"))
# the label is reversed, see chapter 5 of Biostatistics
heart$disease <- heart$target == 0
well <- heart[!heart$disease, ]
c(without_disease = nrow(well),
  chest_pain = sum(well$cp > 0),
  typical_angina = sum(well$cp == 3))
```

    without_disease      chest_pain  typical_angina 
                164             125              16 

{{% /lectures/code %}}

## Ask them what, exactly?

The obvious question is short. "Are you sad, yes or no?"

It fails in two ways. First, people put the line in different places. One says
yes after a bad afternoon, another only after a bad month, so the same "yes" can
mean different things. Second, there is nothing in between. A patient who is a
little low and one who cannot get out of bed give the same answer. And if a
single answer is a slip of the finger, nothing else can correct it.

Think of a parent at night without a thermometer. A fever cannot be seen as a
thing, yet the parent decides quite well from a hot forehead, shivering, red
cheeks and thirst. No single sign is proof. Together they point somewhere.

Sadness, anxiety and stress are like that. Psychologists call such a thing a
**construct**: something we cannot observe directly, and infer from several
answers that should move together if it is there.

## Nine questions, one number

A common set of such questions for depression is the **PHQ-9**, the Patient
Health Questionnaire with nine questions. Each one, called an **item**, asks how
often something bothered you in the last two weeks: little interest, feeling
down, poor sleep, tiredness, appetite, feeling a failure, trouble
concentrating, moving slowly or restlessly, and thoughts that you would be
better off dead or of hurting yourself.

There are four answers: not at all, several days, more than half the days, and
nearly every day. They are stored as 0, 1, 2 and 3. Answers on a short ordered
ladder like this are called **Likert** answers.

Our file holds a random part of the answers of students at a medical university
in China, collected online in 2021.[^2] Here are two of them.

The total on the right is the **sum score**, between 0 and 27. Both students
reach 9, by very different routes. The first says "several days"
to many things. The second says "nearly every day" to two of them, and "not at
all" to most. A sum forgets which questions it came from. That is the price of
one number, and often worth paying.

One item should never disappear into a sum. The ninth, `phq9`, asks about
thoughts of being better off dead or of self-harm. In a real clinic, any answer
above 0 is followed up by a person the same day, whatever the total.

Adding also assumes that the steps on the ladder are roughly equal. Whether that
is safe is the question of
[How Far Is "Often" from "Always"?](/lectures/stats-in-psych/ordinal/)

{{% lectures/code %}}

``` r
raw <- read.csv("../../data/mind.csv")
two <- raw[raw$person %in% c(2, 3809),
           c("person", paste0("phq", 1:9))]
two$total <- rowSums(two[-1])
two
```

         person phq1 phq2 phq3 phq4 phq5 phq6 phq7 phq8 phq9 total
    2         2    1    1    1    1    1    0    2    2    0     9
    3809   3809    3    0    0    1    0    3    2    0    0     9

{{% /lectures/code %}}

## A band is not a diagnosis

A number on its own says little, so the authors of the PHQ-9 marked points on
it: 5, 10, 15 and 20 stand for mild, moderate, moderately severe and severe
depression.[^3] In R, `cut()` sorts scores into these **bands**.

Both students land in "mild", one point under the next band. A patient with 9
and one with 10 are nearly the same person, and they carry different words. The
bands are signposts on a continuous road.

Nor is a band a diagnosis. In the original study, patients of primary care and
of obstetrics and gynaecology clinics filled in the form, and some were also
interviewed by a mental health professional. A score of 10 or more picked up
88% of those with major depression in the interview. It also correctly stayed
below 10 for 88% of those without it. So it misses some people and flags
others who do not have the condition. It is a screening result: a reason to talk
to someone.

The other questionnaires in the file work the same way. The GAD-7 has seven
items on anxiety, the Insomnia Severity Index seven on sleep, and the Perceived
Stress Scale (PSS) fourteen on stress. Before we add any of them, we have to
look at what is in the file.

{{% lectures/code %}}

``` r
bands <- c("minimal", "mild", "moderate",
           "moderately severe", "severe")
cut(two$total, c(-1, 4, 9, 14, 19, 27), labels = bands)
```

    [1] mild mild
    Levels: minimal mild moderate moderately severe severe

{{% /lectures/code %}}

## Ages of 1 and 99

The top row is an age, the row below it the number of records. A university
student aged 1 does not exist. Most of the flagged records, though, are 17 year
olds, who may well be real students. We leave them out too, because we study
adults from 18 to 60. That is a choice, and it belongs in the report.

Impossible ages announce themselves. A wrong answer on a stress item looks
exactly like a right one.

{{% lectures/code %}}

``` r
range(raw$age)
```

    [1]  1 99

``` r
outside <- raw$age < 18 | raw$age > 60
table(raw$age[outside])
```

     1 10 13 17 99 
     1  1  1 32  1 

{{% /lectures/code %}}

## Do as the textbook says

The PSS has a twist.[^4] Seven items are worded negatively, such as feeling
nervous and stressed, or finding that difficulties pile up. Seven are worded
positively, such as feeling confident, or feeling that things are going your
way. The file stores answers from 1 (never) to 5 (very often).

Feeling confident very often is the opposite of stress. So every textbook says:
**reverse** the positive items before you add, so that a high number always
means more stress. On a scale from 1 to 5 the new value is 6 minus the old one.

We do as told, and then ask whether the stress total moves with depression, as
it surely should. The tool is the
[correlation](/lectures/biostatistics/cor/): 0 means no straight-line link, 1 a
perfect one.

Added as they are stored, stress and depression correlate at
0.50. After doing the correct thing,
0.14. Following the manual has nearly
destroyed the most predictable link in psychology.

We have seen this before, when
[a label lied](/lectures/biostatistics/independence/). Perhaps somebody has
already reversed these items, and we have just turned them back.

{{% lectures/code %}}

``` r
items <- paste0("pss", 1:14)
turned <- c(4, 5, 6, 7, 9, 10, 13) # worded positively
flipped <- raw[items]
flipped[turned] <- 6 - flipped[turned]
phq <- rowSums(raw[paste0("phq", 1:9)])
c(as_stored = cor(rowSums(raw[items]), phq),
  reversed = cor(rowSums(flipped), phq))
```

    as_stored  reversed 
    0.5042050 0.1376057 

{{% /lectures/code %}}

## One row

Look at a single student, first as the file has them, then with the seven
values turned.

The first row has 1 on every negative item and 5 on every positive one. There
are two ways to read it.

- If the values are **not** yet reversed, this is a calm person: never upset,
  never nervous, very often confident. A sensible set of answers.
- If the values **are** already reversed, the 5s were 1s on the screen. The
  student answered "never" fourteen times: never nervous, and also never
  confident. The same button, all the way down.

The last number is the clue. The column `pss_sec` is the median time in seconds
for one stress question, and here it is
0.51. To give the first kind of answer you must
read each sentence, notice whether it is positive, and jump to the other end of
the scale. Half a second is very little for that. Still, one row cannot settle
it, and 191
records have exactly this pattern. We need the crowd.

{{% lectures/code %}}

``` r
one <- rbind(in_the_file = unlist(raw[raw$person == 27, items]),
             turned_back = unlist(flipped[raw$person == 27, ]))
colnames(one) <- 1:14
one
```

                1 2 3 4 5 6 7 8 9 10 11 12 13 14
    in_the_file 1 1 1 5 5 5 5 1 5  5  1  1  5  1
    turned_back 1 1 1 1 1 1 1 1 1  1  1  1  1  1

``` r
raw$pss_sec[raw$person == 27]
```

    [1] 0.51

{{% /lectures/code %}}

## Ask the fast ones

The two readings predict different things. Sort the students by how fast they
answered. For each group, add up the seven negative items, add up the seven
positive items as they stand in the file, and correlate the two sums. Then
correlate each of them with the PHQ-9.

Read the column `two_kinds` from top to bottom. It is the correlation between
the two sums, for each speed. <a href="#fig-speed" class="quarto-xref">Figure 1</a> draws it, with a 95% confidence
interval: a range that shows how far chance alone could move each point.

<figure id="fig-speed">
<img src="figures/fig-speed-1.svg" alt="Six points from left to right by answering speed. Under 1 second the correlation is strongly negative, near -0.8. From 1 to 2 seconds it is close to zero. From 2 seconds on it is positive, between about 0.3 and 0.5. A dashed line marks zero." loading="lazy">
<figcaption>Figure 1: Students. Correlation between the sum of the seven negative and the seven positive stress items, as stored, by median seconds for one question. Bars are 95% confidence intervals.</figcaption>
</figure>

Among students who took 2 seconds or more, the two kinds of item **rise
together**, and both rise with depression. In the slowest group the positive
items, as stored, correlate with the PHQ-9 at
0.46. If the 5s there meant "very
often confident", we would have to believe that the more depressed a student
was, the more confident they felt. Among careful readers, a high stored value on
a positive item means more stress. The items are already reversed.

Among the 597 students under 1 second, the sums
pull hard in opposite directions, at
-0.80. They pressed one button for every
sentence, whatever it said. Press "never" throughout and the file shows low
negative items and high positive items. Press "often" throughout and it shows
the reverse. That is a negative correlation, manufactured by the button. The
group from 1 to 2 seconds sits near zero, a mixture of the two habits.

It also explains what survived our reversal. Among the fastest students the
reversed total still correlates with the PHQ-9 at
0.58:
turning the values back restores the button, and a high button on one sheet
tends to go with a high button on the next. From 2 seconds up it is
-0.03.

{{% lectures/code %}}

``` r
negative <- rowSums(raw[items[-turned]])
positive <- rowSums(raw[items[turned]])
pace <- cut(raw$pss_sec, c(0, 1, 2, 3, 4, 5, Inf), right = FALSE,
            labels = c("under 1", "1 to 2", "2 to 3",
                       "3 to 4", "4 to 5", "5 or more"))
speed <- do.call(rbind, lapply(split(seq_along(pace), pace),
  function(i) {
    data.frame(students = length(i),
               two_kinds = cor(negative[i], positive[i]),
               negative_phq = cor(negative[i], phq[i]),
               positive_phq = cor(positive[i], phq[i]))
  }))
round(speed, 2)
```

              students two_kinds negative_phq positive_phq
    under 1        597     -0.80         0.66        -0.47
    1 to 2         320     -0.09         0.62         0.23
    2 to 3         722      0.34         0.70         0.45
    3 to 4         870      0.41         0.65         0.49
    4 to 5         729      0.47         0.67         0.53
    5 or more      762      0.43         0.67         0.46

``` r
library(ggplot2)
speed$pace <- factor(rownames(speed), levels = rownames(speed))
ends <- sapply(split(seq_along(pace), pace), function(i)
  cor.test(negative[i], positive[i])$conf.int)
speed$low <- ends[1, ]
speed$high <- ends[2, ]
ggplot(speed, aes(pace, two_kinds)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_pointrange(aes(ymin = low, ymax = high), size = 0.8,
                  colour = "#0f7981") +
  geom_text(aes(label = sprintf("%.2f", two_kinds)),
            nudge_x = 0.33) +
  annotate("text", x = 5.5, y = -0.12, label = "pull apart") +
  annotate("text", x = 5.5, y = 0.12, label = "rise together") +
  scale_y_continuous(limits = c(-0.9, 0.6)) +
  labs(x = "Seconds for one stress question",
       y = "Negative with positive items")
```

{{% /lectures/code %}}

## What the paper says

Next, ask the people who made the data. Their article describes who answered
and how the seconds were timed.[^5] Its text says nothing about reversing.
For scoring details it points to the authors' code repository, where we found
the fourteen questions without answer options or scoring direction. We could not
open the supplementary table, which may say more. The published data do include
the authors' own stress total, and in all but one row it is the plain sum of the
stored answers, counted from 0.

We do not know whether the web form or a later script turned the values round.
For scoring it makes no difference: **add them as they are**.

## One cleaning, for every chapter

Every later chapter that uses these students starts with the same lines. They
keep adults from 18 to 60, drop those who pressed one button for all fourteen
stress items, and drop those with a median under one second per question on the
PHQ-9 or the PSS.

Turning the values back appears once more, in `pressed`, only to find what the
finger did. The scores use the stored values. How much did each rule take?
Records can break several rules, so we count them in order.

Speed and the single button remove about
19 in 100.
No single check catches every kind of careless answer.[^6] Ours will have
removed a few honest people, and kept a few who clicked at random.

Now run the check that belongs to every new questionnaire. Correlate each item
with the sum of the others. After any reversing, all should be positive.

Thirteen items go with the rest. Item 12 does not. It asks about thinking of
things you have to accomplish, which a calm, busy person may well do. We keep it,
because that is the scale as published, and the chapter on
[structure](/lectures/stats-in-psych/efa/) is the place to question it. Stress
and depression now correlate at 0.65.
Reverse the seven items once more and it is
-0.01.

The line at one second is a choice. So try others, keeping the other two rules.

The link between stress and depression changes little. The mean depression score
creeps up as the cut gets stricter, because hurried students tended to report
less. Pick the cut before you see your result, and report it.

{{% lectures/code %}}

``` r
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

``` r
c(start = nrow(raw),
  age = sum(outside),
  same_button = sum(same_button & !outside),
  too_fast = sum(too_fast & !same_button & !outside),
  left = nrow(mind))
```

          start         age same_button    too_fast        left 
           4000          36         249         527        3188 

``` r
rest <- function(i) {
  cor(mind[[i]], rowSums(mind[setdiff(items, i)]))
}
round(sapply(items, rest), 2)
```

     pss1  pss2  pss3  pss4  pss5  pss6  pss7  pss8  pss9 pss10 pss11 pss12 pss13 
     0.50  0.59  0.56  0.46  0.59  0.62  0.66  0.38  0.66  0.49  0.42 -0.08  0.58 
    pss14 
     0.56 

``` r
sapply(c("0.5 s" = 0.5, "1 s" = 1, "2 s" = 2), function(limit) {
  keep <- !outside & !same_button &
    raw$phq_sec >= limit & raw$pss_sec >= limit
  x <- raw[keep, ]
  dep <- rowSums(x[paste0("phq", 1:9)])
  stress <- rowSums(x[items]) - 14
  c(students = nrow(x), mean_phq = mean(dep),
    with_stress = cor(stress, dep))
}) |> round(2)
```

                  0.5 s     1 s     2 s
    students    3531.00 3188.00 2524.00
    mean_phq       3.31    3.44    3.91
    with_stress    0.60    0.65    0.66

{{% /lectures/code %}}

## Who answered?

The 3188 students left are on average
21 years old, and
67% are women. The paper says they were
undergraduate and graduate students of Xinxiang Medical University. They were
told of the survey through their class counsellors, took part voluntarily, and
answered Chinese versions of the scales in February and March 2021, during the
pandemic.

They are not our patients, who are mostly middle-aged or older, in another
country, and sent in about their hearts. We may borrow the **method**: items,
sums and checks. We may not borrow the numbers, or assume that "feeling tired"
says the same about a student and a heart patient. That last point gets
[its own chapter](/lectures/stats-in-psych/invariance/).

## Now there are scores

<figure id="fig-scores">
<img src="figures/fig-scores-1.svg" alt="Four histograms. Depression, anxiety and insomnia scores pile up at or near zero and trail off to the right. Stress scores form a rough hill centred near 18." loading="lazy">
<figcaption>Figure 2: The four sum scores of the students after cleaning. Each bar is one point of the score, and the panels have their own axes.</figcaption>
</figure>

Three of the four scores have a **floor**: many students sit at the lowest
possible value, 46% of them on anxiety, and
the scale cannot tell them apart. These shapes are **skewed**, with a long tail
to the right, so give the median and quartiles. Stress is roughly even.

Most students are "minimal". A total also hides single answers:
200 students answered above 0 on item 9, and
18 of them had a total in the minimal band.

The paper of the dataset says nothing about a follow-up, and we cannot know
what happened to any of these students. A real study plans, before the first
answer comes in, who reads item 9 and how soon.

In a methods section, this is the sentence:

> Depression was measured with the PHQ-9 (total 0 to 27). From 4000
> records we excluded 36 with an age outside 18 to 60,
> 249 that gave the same response to all 14 PSS
> items, and 527 with a median below 1 s
> per question on the PHQ-9 or PSS. PSS items were stored already
> reverse-scored and were summed as stored. The median PHQ-9 score of the
> 3188 students was 3 (quartiles
> 0 and 5), and
> 5.6% scored 10 or more.

Every decision that changes a score is in it, so that a reader can judge or
repeat it.[^7] The common misreading of its last line is
"6 in 100 students are depressed". They
screened at 10 or more, on one occasion, on a form they filled in themselves.

{{% lectures/code %}}

``` r
labels <- c("PHQ-9, 0 to 27", "GAD-7, 0 to 21",
            "ISI, 0 to 28", "PSS-14, 0 to 56")
scores <- data.frame(
  scale = factor(rep(labels, each = nrow(mind)), levels = labels),
  score = c(mind$phq, mind$gad, mind$isi, mind$stress))
ggplot(scores, aes(score)) +
  geom_histogram(binwidth = 1) +
  facet_wrap(~scale, scales = "free") +
  labs(x = "Sum score", y = "Students")
```

``` r
summary_of <- function(x) {
  c(mean = mean(x), sd = sd(x), median = median(x),
    zero = mean(x == 0))
}
four <- c("phq", "gad", "isi", "stress")
round(sapply(mind[four], summary_of), 2)
```

            phq  gad  isi stress
    mean   3.44 2.05 2.95  18.41
    sd     3.55 2.87 3.42   8.19
    median 3.00 1.00 2.00  18.00
    zero   0.27 0.46 0.30   0.00

``` r
band <- cut(mind$phq, c(-1, 4, 9, 14, 19, 27), labels = bands)
as.data.frame(table(band))
```

                   band Freq
    1           minimal 2164
    2              mild  847
    3          moderate  133
    4 moderately severe   37
    5            severe    7

{{% /lectures/code %}}

## Is three points a lot?

The team, meanwhile, has run a trial of
counselling in our heart patients, against friendly phone calls, with a PHQ-9
every week. **The trial is simulated.** A script made up every answer in it, no
patient was ever counselled, and it says nothing about whether counselling
works. Only age, sex and diagnosis come from the folder.

After twelve weeks the simulated patients who got counselling score
2.5 points lower than those
who got calls. They also started
0.5 points higher, so a
comparison that allows for the start makes the gap nearer three. Only
232 of 302 patients still had a score
in the last week, which is a problem for another day.

"Three points," says the doctor, who knows what 10 mm Hg of blood pressure
means. "Is that a lot?"

We can now build a score and say what is in it. We cannot yet say how big a
point is. That is the next chapter,
[How Big Is a Point?](/lectures/stats-in-psych/effect/)

{{% lectures/code %}}

``` r
therapy <- read.csv("../../data/therapy.csv") # SIMULATED
last <- subset(therapy, week == 12 & !is.na(phq))
aggregate(phq ~ arm, data = last, FUN = mean)
```

              arm      phq
    1       calls 9.454545
    2 counselling 7.000000

{{% /lectures/code %}}

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the widely
    shared [heart.csv](/lectures/data/heart.csv), which has its own column codes.

[^2]: Su, Z. (2023). *Data from: Temporal dynamics in psychological
    assessments* &#91;Dataset&#93;. Zenodo. <https://doi.org/10.5281/zenodo.10423537>.
    Licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
    [mind.csv](/lectures/data/mind.csv) is a random 4,000 of its 24,292
    students, left untidied on purpose.

[^3]: Kroenke, K., Spitzer, R. L., & Williams, J. B. W. (2001). The PHQ-9:
    validity of a brief depression severity measure. *Journal of General
    Internal Medicine*, 16(9), 606-613.
    <https://doi.org/10.1046/j.1525-1497.2001.016009606.x>

[^4]: Cohen, S., Kamarck, T., & Mermelstein, R. (1983). A global measure of
    perceived stress. *Journal of Health and Social Behavior*, 24(4), 385-396.
    <https://doi.org/10.2307/2136404>

[^5]: Su, Z., Liu, R., Wei, Y., et al. (2024). Temporal dynamics in
    psychological assessments: a novel dataset with scales and response times.
    *Scientific Data*, 11, 1046. <https://doi.org/10.1038/s41597-024-03888-8>

[^6]: Meade, A. W., & Craig, S. B. (2012). Identifying careless responses
    in survey data. *Psychological Methods*, 17(3), 437-455.
    <https://doi.org/10.1037/a0028085>

[^7]: Flake, J. K., & Fried, E. I. (2020). Measurement schmeasurement:
    questionable measurement practices and how to avoid them. *Advances in
    Methods and Practices in Psychological Science*, 3(4), 456-465.
    <https://doi.org/10.1177/2515245920952393>
