---
title: Between the Doorstep and the Table
description: >-
  The survey is back, in a box of forms typed in twice. Swapped digits, copied
  readings and a height of 1.66 centimetres: how to find the faults, and what to
  do with them.
date: 2025-02-15T00:00:00.000Z
weight: 70
tags:
  - epidemiology
  - data-quality
  - r
math: true
aliases:
  - /lectures/comm-epid/fieldwork/
  - /lectures/comm-epid/fieldwork/slide/
params:
  kind: lecture
---


The health officer of the district, who answers for everybody who lives in it,
puts a box on your desk. These are the forms of the survey planned in
[Thirty Villages](/lectures/community-epidemiology/survey/). Six field workers each
visited five villages, one village a day, and saw one adult behind each of
12 doors. The district, its people, the forms and every
fault in them are **simulated**, so that at the end we can check what we caught.

"Two people have typed them all in, separately," says the health officer. "So
how many have high blood pressure?" You open one of the files and meet a man who
is 1.66 cm tall. A computer would not mind. It would work out his body
mass index, weight divided by height squared, as 240,000 instead
of about 24, and carry on. Before we count anything, we have to ask what happened to each number
between the doorstep and this table.

{{% lectures/code %}}

``` r
forms <- read.csv("../../data/forms.csv") # simulated
first <- subset(forms, entry == 1, -entry)  # one typist
second <- subset(forms, entry == 2, -entry) # another
c(first = nrow(first), second = nrow(second))
```

     first second 
       360    363 

``` r
first[which(first$height < 2),
      c("form", "sex", "height", "weight")]
```

        form    sex height weight
    52  F052   male   1.75   81.5
    133 F133   male   1.66   65.6
    215 F215 female   1.47   55.7
    259 F259 female   1.53   66.9

{{% /lectures/code %}}

## It starts before the first knock

A number begins as a question. The **questionnaire** is the list of questions
and measurements, asked in the same order and words at every door. Ours asks
"has anybody told you that you have high blood pressure?" *before* the cuff goes
on, so that the reading cannot colour the answer.

An ethics committee normally sees the plan before anybody knocks. At the door,
before the first question, comes **consent**: who is asking and why, what will be
done, that the person may refuse any or all of it without losing any care, and
who will see the answers. A dangerously high reading also creates a duty that
cannot wait for the analysis: tell the person, and send them to the health
centre.

**Confidentiality** means that a form carries a number, not a name. The list
linking numbers to names is locked away separately. A village, an age and a sex
can be enough to recognise somebody, so the file is not passed around either.

Each answer also needs one agreed way of being written. That list is the
**data dictionary**.

{{% lectures/table %}}
<div class="table-scroll">

| Item | Written as | Allowed |
|:---------------------|:--------------------------|:-----------------------|
| Date of the visit | year-month-day | 4 March to 12 April 2024 |
| Height | in cm | 120 to 200 |
| Told of high pressure | 1 yes, 0 no, 9 does not know | only these codes |
| Taking medicine for it | 1 yes, 0 no | 1 only if told is 1 |

</div>
<!--slot-->
Four lines of the data dictionary of our simulated survey.
{{% /lectures/table %}}

A **code** such as 9 is a label that looks like a number. Add up the answers
about being told as they stand, and every "does not know" counts as nine times
yes:
"33% were told", where among those who knew
it is 11%.

{{% lectures/code %}}

``` r
table(second$told)
```

      0   1   9 
    317  37   9 

{{% /lectures/code %}}

## One row for each person

We want a **line list**: a table with one row for each person. We have two files
that should both be that table, and they differ even in length.

{{% lectures/walkthrough id="1" %}}
How do the rows add up to the forms in the box?
<!--slot-->

1.  Count the rows of the two files.

    360 and 363

2.  In the second, 3 forms were typed twice, the same from end to end.
    Drop the copies.

    363 - 3 = 360

3.  The first has the right length, but two rows are numbered F213 and none F214.

4.  Take both paper forms out of the box. One says F214. Give that row its
    number back.

{{% lectures/result %}}

Both files now hold the same 360 forms, once each.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

Dates differ too. One typist wrote 4 March 2024 as 2024-03-04, the other as
04/03/2024. Read that the American way, month first, and it is 3 April, also a
day of the survey. On 192 of the
360 forms, reading it so would give a wrong date that looks
perfectly good. So the agreed form is **year-month-day**, which reads only one way and sorts by itself.

{{% lectures/code %}}

``` r
table(table(second$form))        # how often a number appears
```

      1   2 
    357   3 

``` r
first$form[duplicated(first$form)]
```

    [1] "F213"

``` r
setdiff(second$form, first$form) # numbers the first file lacks
```

    [1] "F214"

``` r
before <- first # keep the files as they came
second <- unique(second) # drop rows typed twice
again <- which(first$form == "F213")[2]
first$form[again] <- "F214" # the paper form says F214
first <- first[order(first$form), ]
second <- second[order(second$form), ]
stopifnot(identical(first$form, second$form))
```

``` r
raw <- second$date
first$date <- as.Date(first$date)
second$date <- as.Date(raw, format = "%d/%m/%Y")
us <- as.Date(raw, format = "%m/%d/%Y") # month first
sum(us != second$date, na.rm = TRUE) # wrong and not noticed
```

    [1] 192

{{% /lectures/code %}}

## Type it twice

Now each row has a partner. With **double entry**, two people type the same
paper separately and a computer lists every place where they differ. They rarely
slip at the same spot in the same way.

Here they differ in 22 places. A lower pressure reads
805. Others hide better: form F045
has an upper pressure of 103 in one file
and 130 in the other, both ordinary.

Which is right? The file cannot tell us, and our opinion does not count. We take
those forms out of the box and see which typist copied each one right.

Where both typists made the same slip, though, their files agree. Finding that
needs another question: does the number make sense?

{{% lectures/code %}}

``` r
items <- setdiff(names(first), "form")
text <- function(x) ifelse(is.na(x), "", as.character(x))
differs <- sapply(items, function(i) {
  text(first[[i]]) != text(second[[i]])
})
colSums(differs)[colSums(differs) > 0]
```

       age height weight   sbp1   dbp1 
         5      4      3      8      2 

``` r
at <- which(differs, arr.ind = TRUE)
queries <- data.frame(
  form = first$form[at[, 1]],
  item = items[at[, 2]],
  typist1 = mapply(function(r, i) first[r, i],
                   at[, 1], items[at[, 2]]),
  typist2 = mapply(function(r, i) second[r, i],
                   at[, 1], items[at[, 2]]),
  row.names = NULL
)
head(queries[order(queries$form), ])
```

       form   item typist1 typist2
    10 F012 weight   58.50     585
    13 F045   sbp1  103.00     130
    6  F052 height    1.75     175
    1  F070    age   24.00      42
    2  F074    age   18.00      81
    3  F091    age   37.00      73

``` r
# Read off the paper: the second typist is right on these forms,
# the first typist on all the other forms with a disagreement.
second_right <- c("F045", "F052", "F133", "F152", "F182",
  "F215", "F219", "F230", "F259", "F306", "F328")
clean <- first
for (k in seq_len(nrow(queries))) {
  r <- which(clean$form == queries$form[k])
  i <- queries$item[k]
  if (queries$form[k] %in% second_right)
    clean[r, i] <- second[r, i]
}
```

{{% /lectures/code %}}

## Numbers that cannot be

A **range check** asks whether a value lies where such values can lie. The
limits are written down before the data arrive.

<figure id="fig-range">
<img src="figures/fig-range-1.svg" alt="Three strips of dots for height, weight and lower blood pressure. Most dots sit inside a shaded allowed range. Four heights lie near zero, two lower pressures near 800, and no weight lies outside the range in this file." loading="lazy">
<figcaption>Figure 1: One typist’s file of the simulated survey, before any repair. Values outside the allowed range (shaded) are drawn as triangles.</figcaption>
</figure>

The four very short people in <a href="#fig-range" class="quarto-xref">Figure 1</a> were typed in metres. Multiplying by
100 is tempting. Do not: the form is in the box, and a guess that is usually
right is sometimes false.

A **logic check** asks whether two values can both be true. Age must agree with
year of birth. A yes to medicine needs a yes to having been told. And two
readings minutes apart should not differ much: we look at any pair more than
20 mm Hg apart.

That last rule catches form F133, our short man again: 193, then
138.
Both typists typed 193, and the paper says 139. So the two methods cover each other. Of
24 typing slips in the two files, comparing found 22, and rules
on each file alone would have found 21. Together they found all
24. A study with simulated blood pressures reached a similar view: typing
twice does not replace looking for implausible values.[^1]

On 7 forms a person never told
of high blood pressure is taking medicine for it. The paper says so too. One
answer is wrong, or the person does not know what the medicine is for, and we
cannot tell from a desk. Both answers become missing, and the question goes back
to the village.

{{% lectures/takeaway %}}

Never fill a doubt with a guess: go back to the paper or to the person, and if
you cannot, leave it empty.

{{% /lectures/takeaway %}}

Another 21 forms have answers but no measurements.
Perhaps the person declined the cuff, which is their right. The forms do not
say.

{{% lectures/code %}}

``` r
library(ggplot2)
limits <- data.frame(
  item = c("Height (cm)", "Weight (kg)",
           "Lower pressure (mm Hg)"),
  low = c(120, 30, 40), high = c(200, 150, 150))
dots <- do.call(rbind, lapply(1:3, function(k) {
  x <- before[[c("height", "weight", "dbp1")[k]]]
  data.frame(limits[k, ], value = x[!is.na(x)],
             row.names = NULL)
}))
dots$out <- dots$value < dots$low | dots$value > dots$high
set.seed(1) # scatter the dots the same way every time
ggplot(dots) +
  geom_rect(data = limits, aes(xmin = low, xmax = high),
            ymin = -1, ymax = 1, fill = "#0f7981",
            alpha = 0.15) +
  geom_jitter(aes(value, 0, shape = out, colour = out),
              height = 0.4, width = 0, size = 2) +
  facet_wrap(~item, ncol = 1, scales = "free_x") +
  scale_shape_manual(values = c(16, 17), guide = "none") +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
                      guide = "none") +
  labs(x = NULL, y = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

``` r
rules <- function(d) {
  cbind(
    age = d$age < 18 | d$age > 100,
    height = d$height < 120 | d$height > 200,
    weight = d$weight < 30 | d$weight > 150,
    upper = pmin(d$sbp1, d$sbp2) < 70 |
      pmax(d$sbp1, d$sbp2) > 250,
    lower = pmin(d$dbp1, d$dbp2) < 40 |
      pmax(d$dbp1, d$dbp2) > 150,
    day = d$date < as.Date("2024-03-04") |
      d$date > as.Date("2024-04-12"),
    birth = abs(d$age - (2024 - d$birth_year)) > 1,
    apart = abs(d$sbp1 - d$sbp2) > 20 |
      abs(d$dbp1 - d$dbp2) > 20,
    medicine = d$treated == 1 & d$told != 1
  )
}
colSums(rules(clean), na.rm = TRUE)
```

         age   height   weight    upper    lower      day    birth    apart 
           0        0        0        0        0        0        0        1 
    medicine 
           7 

``` r
odd <- which(rules(clean)[, "apart"])
clean[odd, c("form", "sbp1", "sbp2")]
```

        form sbp1 sbp2
    133 F133  193  138

``` r
both_wrong <- clean$form[odd]
second[second$form == both_wrong, c("form", "sbp1", "sbp2")]
```

        form sbp1 sbp2
    493 F133  193  138

``` r
clean$sbp1[odd] <- 139 # what the paper form says
```

``` r
# How many of the typing slips would the rules find on their own,
# in each file as it was typed?
second_file <- second
first_file <- before
first_file$form[again] <- "F214"
first_file <- first_file[order(first_file$form), ]
# the rules that look at each measured item
about <- list(age = c("age", "birth"), height = "height",
  weight = "weight", sbp1 = c("upper", "apart"),
  sbp2 = c("upper", "apart"), dbp1 = c("lower", "apart"),
  dbp2 = c("lower", "apart"))
# wrong values in one typed file, and how many a rule points to
tally <- function(d) {
  hit <- rules(d)
  sapply(names(about), function(i) {
    wrong <- which(d[[i]] != clean[[i]])
    seen <- hit[wrong, about[[i]], drop = FALSE]
    c(slips = length(wrong),
      rules = sum(rowSums(seen, na.rm = TRUE) > 0))
  }) |> rowSums()
}
total <- tally(first_file) + tally(second_file)
slips <- total[["slips"]]
by_rules <- total[["rules"]]
by_twice <- nrow(queries)
c(slips = slips, compared = by_twice, rules = by_rules)
```

       slips compared    rules 
          24       22       21 

``` r
stopifnot(slips == by_twice + 2, length(odd) == 1,
          both_wrong == "F133")
```

``` r
never <- which(rules(clean)[, "medicine"])
clean$form[never]
```

    [1] "F029" "F150" "F163" "F175" "F255" "F295" "F305"

``` r
clean$told[never] <- NA
clean$treated[never] <- NA
clean$told[clean$told %in% 9] <- NA # "does not know"
```

{{% /lectures/code %}}

## Too many round numbers

Every value can be possible and the whole still wrong. So we look at many values
together, worker by worker. On a cuff that shows every whole number, a pressure
is as likely to end in 3 as in 0, so each last digit should turn up in about one
reading in ten.

<figure id="fig-digits">
<img src="figures/fig-digits-1.svg" alt="Two bar charts of the last digit, 0 to 9. For worker 4 there is one bar, at 0, reaching 100 per cent. For the other five workers together all ten bars stand close to the dashed line at 10 per cent." loading="lazy">
<figcaption>Figure 2: The last digit of every reading in the simulated survey. The dashed line marks one in ten.</figcaption>
</figure>

In <a href="#fig-digits" class="quarto-xref">Figure 2</a>, all 228 readings of worker 4 end in zero.
This is **digit preference**: writing a favoured number instead of the one seen.
It is no proof of bad faith. Perhaps nobody showed how precisely to write, or
the cuff is hard to read. Sit down together, watch a measurement,
check the cuff.

No reading moves by more than 5. Does it matter? We can round good readings
ourselves and see.

{{% lectures/walkthrough id="2" %}}
What does rounding do to a count of high blood pressure?
<!--slot-->

High blood pressure, here as everywhere in this course, means a mean of
140/90 mm Hg or higher, or ever told of it, or taking medicine for it.

1.  Take the 248 forms whose readings we trust, and count who has it.

    76 of 248, or 31%

2.  Round every reading to the nearest ten, and count again.

    100 of 248, or 40%

3.  See who changed sides.

    24 more count as high, 0 fewer

{{% lectures/result %}}

Rounding alone raises the share from 31% to
40%.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

A true 137 becomes 140 and crosses the line; a true 143 also becomes 140 and
stays over it. Rounding that looks harmless on one form can push a district's
count up.

{{% lectures/code %}}

``` r
long <- data.frame(
  worker = rep(clean$worker, 4),
  reading = c(clean$sbp1, clean$sbp2, clean$dbp1, clean$dbp2))
long <- long[!is.na(long$reading), ]
long$zero <- long$reading %% 10 == 0
round(tapply(long$zero, long$worker, mean), 2)
```

       1    2    3    4    5    6 
    0.09 0.16 0.13 1.00 0.14 0.10 

``` r
long$who <- factor(ifelse(long$worker == 4, "Worker 4",
                          "The other five workers"),
                   levels = c("Worker 4",
                              "The other five workers"))
share <- as.data.frame(prop.table(
  table(who = long$who, digit = long$reading %% 10), 1))
ggplot(share, aes(digit, Freq)) +
  geom_col(fill = "#0f7981") +
  geom_hline(yintercept = 0.1, linetype = "dashed") +
  facet_wrap(~who, ncol = 1) +
  scale_y_continuous(labels = function(x) paste0(100 * x, "%")) +
  labs(x = "Last digit of a reading", y = "Share of readings")
```

``` r
clean$same <- clean$sbp1 == clean$sbp2 & clean$dbp1 == clean$dbp2
clean$visit <- ave(as.numeric(clean$date), clean$worker,
  FUN = function(d) match(d, sort(unique(d))))
with(clean, tapply(same, list(worker = worker, visit = visit),
                   sum, na.rm = TRUE))
```

          visit
    worker 1 2  3  4  5
         1 0 0  0  0  0
         2 0 0  0  0  0
         3 0 0  0  0  0
         4 4 3  3  4  6
         5 0 0  0  0  0
         6 0 0 10 12 12

``` r
high <- function(d) {
  upper <- rowMeans(cbind(d$sbp1, d$sbp2), na.rm = TRUE)
  lower <- rowMeans(cbind(d$dbp1, d$dbp2), na.rm = TRUE)
  upper >= 140 | lower >= 90 |
    d$told %in% 1 | d$treated %in% 1
}
copied <- clean$worker == 6 & clean$visit >= 3
good <- clean[clean$worker != 4 & !copied &
                !is.na(clean$sbp1), ]
rounded <- good
for (i in c("sbp1", "sbp2", "dbp1", "dbp2"))
  rounded[[i]] <- 10 * round(good[[i]] / 10)
c(forms = nrow(good), as_read = sum(high(good)),
  rounded = sum(high(rounded)))
```

      forms as_read rounded 
        248      76     100 

{{% /lectures/code %}}

## One reading, written twice

Each person was to be measured twice, and two readings rarely agree in both
pressures. So for each worker and village we count the forms where the second
repeats the first.

<figure id="fig-copied">
<img src="figures/fig-copied-1.svg" alt="A grid of six workers by five village visits. Workers 1, 2, 3 and 5 show 0 in every cell. Worker 4 has a few in each cell. Worker 6 shows none in the first two villages and every measured form in the last three: 10 of 10, 12 of 12 and 12 of 12." loading="lazy">
<figcaption>Figure 3: Forms of the simulated survey whose second reading is identical to the first, out of those measured, by worker and village in order of visit.</figcaption>
</figure>

In <a href="#fig-copied" class="quarto-xref">Figure 3</a>, workers 1, 2, 3 and 5 never do. Worker 4 does 20 times,
which rounding explains. Worker 6 never does in the first two villages, and then
34 times in 34. A broken cuff, no time to wait between
readings, an illness: we do not know. A kind question, asked that same week,
might have told us.

We cannot take those 34 second readings for measurements, so they
become missing.

Worker 4's lost digits cannot be recovered. Yet the readings of 57
people, each nearly right, are too many to throw away. We keep them, mark them,
and look at the result with and without them.

{{% lectures/code %}}

``` r
cells <- aggregate(cbind(same, measured = 1) ~ worker + visit,
                   data = clean, FUN = sum)
cells$share <- cells$same / cells$measured
ggplot(cells, aes(factor(visit), factor(worker, levels = 6:1))) +
  geom_tile(aes(fill = share), colour = "white") +
  geom_text(aes(label = paste0(same, "/", measured),
                colour = share > 0.7)) +
  scale_fill_gradient(low = "#eef3f3", high = "#8a4b00",
                      limits = c(0, 1), guide = "none") +
  scale_colour_manual(values = c("black", "white"),
                      guide = "none") +
  labs(x = "Village, in order of visit", y = "Worker") +
  theme(panel.grid.major = element_blank())
```

``` r
clean$sbp2[copied] <- NA
clean$dbp2[copied] <- NA
clean$rounded <- clean$worker == 4 # kept, but marked
```

{{% /lectures/code %}}

## What the cleaning did

Every change goes into a **cleaning log**: which form, what was there, what is
there now, and why. Ours has 77 lines. The files from the field stay untouched and the code makes a
clean copy, so anybody can check our work or undo it.[^2]

{{% lectures/table %}}
<div class="table-scroll">

| Form     | Was                        | Now          | Why                  |
|:---------|:---------------------------|:-------------|:---------------------|
| F048     | typed twice                | one copy     | same row             |
| F133     | height 1.66                | 166          | paper form           |
| F133     | pressure 193               | 139          | paper form           |
| F029     | never told, takes medicine | both empty   | cannot both hold     |
| Worker 6 | readings repeated          | second empty | not a second reading |

</div>
<!--slot-->
Five lines from the cleaning log of our simulated survey.
{{% /lectures/table %}}

We made the box ourselves, so we can do what no real study can: compare with the
list of [planted faults](/lectures/data/district.R).

{{% lectures/table %}}
<div class="table-scroll">

| Planted fault               | How many | Typed twice |        Other checks |
|:----------------------------|---------:|------------:|--------------------:|
| Typing slips                |       24 |          22 |         21 by rules |
| Rows copied or misnumbered  |        4 |           4 | all, by form number |
| Medicine without being told |        7 |           0 |       all, by rules |
| Readings copied             |       34 |           0 |      all, by worker |
| Readings rounded            |       57 |           0 |      all, by worker |
| Not measured                |       21 |           0 |    all, by counting |

</div>
<!--slot-->
Simulated survey: what each way of looking found. Slips are counted as values, rows as rows, the rest as forms.
{{% /lectures/table %}}

Found is not repaired. Slips and copied rows could be put right. The rest we
could only mark or leave empty.

{{% lectures/keynumber %}}
98
<!--slot-->

forms carry a fault that was already on the paper: rounded, copied or
contradictory. Typing twice showed none of these faults.

{{% /lectures/keynumber %}}

So look at the data while the workers are still in the field.

{{% lectures/takeaway %}}

Typing twice checks the copy against the paper. It cannot check the paper
against the person.

{{% /lectures/takeaway %}}

And the health officer's question? Of the 339 people who were
measured, 31% have high blood pressure in the cleaned
file, against 34% in one typist's file as it came. The
difference is 10 people: 5 were counted only for that
contradictory answer about medicine, 5 for a slipped digit. Without worker
4 it is 31%, hardly different. That does
not clear the rounding, since worker 4 saw other villages. And all these are
shares of the people on the forms, not yet of the district, which needs the
weights of [Thirty Villages](/lectures/community-epidemiology/survey/).

{{% lectures/deeper %}}
The formal version: what double entry assumes, and what to report
<!--slot-->

Compare the two files cell by cell. The **discrepancy rate** is

$$r = \frac{d}{n \times k}$$

with \(d\) cells that differ, \(n\) forms and \(k\) items on each. Here it is
22 / (360 x 15), or
0.41 in 100 cells. It is
not the error rate of the final file. It misses every cell where both typists
wrote the same wrong thing.

Double entry takes for granted that the two typists work separately, from the
same paper, and that their slips are unrelated. If one copies from the other's
screen, or both misread one badly written digit, they agree and are both wrong.
It also says nothing about the paper itself.

Each repair is a judgement too. With both answers about medicine set to
missing, those people are judged by the cuff alone, which would miss anyone who
really is on treatment.

A guide to data cleaning, cited above for the log, describes it as a cycle of **screening** (find what is
odd), **diagnosis** (error, true but unusual, or unexplained) and **editing**
(correct, delete, or leave). It recommends reporting the methods, the kinds and
rates of error, what was corrected or removed, and how results differ with and
without what remains doubtful. For our survey:

> All 360 forms (simulated) were entered twice. Repeated rows
> (3) and one wrong form number were put right. The entries then differed
> in 22 of 5,400 cells, settled from
> the paper forms. Range and logic checks found one further typing
> error and 7 contradictory pairs of answers, set to missing.
> The second reading was set to missing on 34 forms because it
> repeated the first. All readings of one field worker
> (57 forms) ended in zero; they were kept and the analysis repeated
> without them (31.3% with,
> 31.2% without).
> "Does not know" was coded as missing. 21 forms had no
> measurements.

The comparison without worker 4 is not a clean test of rounding. Each worker
visited other villages, so leaving one out also changes who is counted.

{{% /lectures/deeper %}}

A count of zeros is easy to read here. It will not always be.

{{% lectures/deeper %}}
Testing for digit preference
<!--slot-->

With milder rounding, compare the counts of all ten endings with a tenth each,
using a chi-squared test (explained in [The Label That
Lied](/lectures/biostatistics/independence/)):

$$X^2 = \sum_{j=0}^{9} \frac{(O_j - E)^2}{E}$$

\(O_j\) is the number of readings ending in digit <span class="lc-nowrap">\(j\),</span> and <span class="lc-nowrap">\(E = n/10\).</span>

A p-value here is how often endings at least this uneven would turn up if all
ten were equally likely. For worker 4 that is practically never. For workers 1,
2, 3 and 5 we see no clear departure, which does not prove that they never
round.

The test takes two things for granted. The first is that all endings are equally
likely when nobody rounds. That is close to true for pressures, unless the
device shows only even numbers. The second is that the readings are independent.
They are not: there are four on a form. Worker 6's copied readings even count a
digit twice, so that worker's value (p = 0.59) means
little. Read all of them as a screen for whom to visit, not as a verdict.

{{% lectures/code %}}

``` r
ends <- table(long$worker, long$reading %% 10)
sapply(1:6, function(w) signif(chisq.test(ends[w, ])$p.value, 2))
```

    [1] 0.880 0.071 0.150 0.000 0.650 0.590

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Limits such as 20 mm Hg are a choice, and somebody has to make it.

{{% lectures/deeper %}}
How tight should a check be?
<!--slot-->

A narrow limit finds more slips and sends you to the box more often for values
that turn out to be right. Here is the check on two readings being far apart,
run on both typed files at three limits.

{{% lectures/table %}}
<div class="table-scroll">

| Limit         | Pairs to look up | Of them slips |
|:--------------|-----------------:|--------------:|
| Over 10 mm Hg |               26 |            10 |
| Over 15 mm Hg |               12 |            10 |
| Over 20 mm Hg |                7 |             7 |

</div>
<!--slot-->
Both typed files of the simulated survey together.
{{% /lectures/table %}}

Choose limits before seeing the data, from what is known about the measurement.
Choosing them afterwards, to catch what you have already seen, flatters the
check. Ours was chosen knowing how the readings were simulated, which no real
study does.

{{% lectures/code %}}

``` r
tried <- sapply(c(10, 15, 20), function(limit) {
  sapply(list(first_file, second_file), function(d) {
    far <- which(abs(d$sbp1 - d$sbp2) > limit)
    wrong <- d$sbp1[far] != clean$sbp1[far]
    c(flagged = length(far), slips = sum(wrong))
  }) |> rowSums()
})
colnames(tried) <- c(10, 15, 20)
tried
```

            10 15 20
    flagged 26 12  7
    slips   10 10  7

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The box goes back on the shelf, and the health officer gets the table. The next
round's form gets two new items, consent and the reason for a missing
measurement, and somebody reads each worker's figures after the first week.

"So now it is correct," says the health officer.

It is clean. It holds faithfully what people said and what the cuff showed. Some
of these people said that nobody had ever told them of high blood pressure, and
their pressure was high. Had nobody told them? Can we take their word? That is
the next chapter, [Nobody Told Me](/lectures/community-epidemiology/measurement/).

{{% lectures/code %}}

``` r
entry <- function(form, item, was, now, why) {
  data.frame(form, item, was = paste(was), now = paste(now), why)
}
paper_right <- queries$form %in% second_right
changes <- rbind(
  entry(c("F048", "F171", "F305"), "row", "twice", "once",
        "same row"),
  entry("F214", "form number", "F213", "F214", "paper form"),
  entry(queries$form, queries$item,
        ifelse(paper_right, queries$typist1, queries$typist2),
        ifelse(paper_right, queries$typist2, queries$typist1),
        "paper form"),
  entry(both_wrong, "sbp1", 193, 139, "paper form"),
  entry(clean$form[never], "told, treated", "0, 1", "empty",
        "cannot both hold"),
  entry(second$form[second$told == 9], "told", 9, "empty",
        "does not know"),
  entry(clean$form[copied & !is.na(clean$sbp1)], "sbp2, dbp2",
        "repeated", "empty", "not a second reading")
)
table(changes$why)
```

        cannot both hold        does not know not a second reading 
                       7                    9                   34 
              paper form             same row 
                      24                    3 

``` r
keep <- setdiff(names(clean), c("same", "visit"))
tidy <- clean[, keep] # one row for each form
path <- file.path(tempdir(), "forms-clean.csv")
write.csv(tidy, path, row.names = FALSE, na = "")
dim(tidy)
```

    [1] 360  17

``` r
done <- tidy[!is.na(tidy$sbp1), ]
typed <- before[!is.na(before$sbp1), ]
c(one_file_raw = mean(high(typed)),
  cleaned = mean(high(done)),
  without_worker4 = mean(high(done[!done$rounded, ])))
```

       one_file_raw         cleaned without_worker4 
          0.3421829       0.3126844       0.3120567 

``` r
# Who is counted in the typed file and no longer in the clean one?
moved <- sum(high(typed)) - sum(high(done))
fixed <- typed
fixed$treated[fixed$told == 0] <- 0
by_answer <- sum(high(typed)) - sum(high(fixed))
left <- sum(high(first_file[!is.na(first_file$sbp1), ]) &
              !high(done))
came <- sum(!high(first_file[!is.na(first_file$sbp1), ]) &
              high(done))
c(moved = moved, by_answer = by_answer)
```

        moved by_answer 
           10         5 

``` r
stopifnot(came == 0, left == moved, moved > by_answer,
          any(done$told %in% 0 & done$sbp1 >= 160))
```

{{% lectures/then %}}
Testing for digit preference
{{% /lectures/then %}}
{{% lectures/then %}}
How tight should a check be?
{{% /lectures/then %}}
{{% /lectures/code %}}

[^1]: Day, S., Fayers, P., & Harvey, D. (1998). Double data entry: what value,
    what price? *Controlled Clinical Trials*, 19(1), 15-24.
    <https://doi.org/10.1016/S0197-2456(97)00096-2>. It concerns clinical
    trials, and puts digit errors into simulated blood pressures.

[^2]: Van den Broeck, J., Argeseanu Cunningham, S., Eeckels, R., & Herbst,
    K. (2005). Data cleaning: detecting, diagnosing, and editing data
    abnormalities. *PLoS Medicine*, 2(10), e267.
    <https://doi.org/10.1371/journal.pmed.0020267>
