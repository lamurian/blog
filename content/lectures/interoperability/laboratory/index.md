---
title: Two Hundred of What?
description: >-
  One tube of blood goes to three laboratories and comes back as three different
  looking results. To know when two results are the same, we need the unit, a
  shared code for the test, and some suspicion.
date: 2023-06-17T00:00:00.000Z
weight: 120
tags:
  - interoperability
  - r
  - loinc
  - laboratory-data
math: true
params:
  kind: lecture
---


The records officer lays three slips of paper on the desk, side by side. Each
one gives a cholesterol.

{{% lectures/table %}}
<div class="table-scroll">

| Slip from          | Name of the test | Result     |
|:-------------------|:-----------------|:-----------|
| Hospital           | Kolesterol total | 202 mg/dL  |
| Private laboratory | Cholesterol      | 5.3 mmol/L |
| Health centre      | Kol              | 202        |

</div>
<!--slot-->
Three slips for cholesterol. All of it is simulated.
{{% /lectures/table %}}

"Which of these people is ill?" asks the doctor.

There is only one person. This is one tube of blood, divided in three and sent
to three laboratories. We let the computer make up the laboratories, their lists
and every result, so that we know the truth and can check our work against it.

At our heart clinic the numbers are your job, and the folder holds 303 patients
examined at the Cleveland Clinic in the 1980s. When one of them fell ill in another town, we read out a
bare 233 and were [asked what it was counted
in](/lectures/interoperability/information/). That call was our
story, and the 233 a real measurement. The records officer, who has charge of our
files, wants to know
when two laboratory results are the same result.

{{% lectures/code %}}

``` r
results <- read.csv("../files/results.csv",
                    colClasses = c(code = "character"),
                    na.strings = "")
lists <- read.csv("../files/catalogue.csv",
                  colClasses = c(code = "character",
                                 loinc = "character"))
```

``` r
one <- results[results$sample == 19, ]
line <- match(paste(one$laboratory, one$code),
              paste(lists$laboratory, lists$code))
one$name <- lists$name[line]
chol <- one[one$code %in% c("1001", "CHOL", "KOL"), ]
chol <- chol[match(c("hospital", "private", "centre"),
                   chol$laboratory), ]
chol[c("laboratory", "name", "value", "unit")]
```

        laboratory             name value   unit
    142   hospital Kolesterol total 202.0  mg/dL
    150    private      Cholesterol   5.3 mmol/L
    156     centre              Kol 202.0   <NA>

{{% /lectures/code %}}

## Pile them up and see

A computer's first idea is to put the three lists in one column and take the
average, 136 for our tube. No blood contains that. The
program did not complain.

The records officer has 60 tubes that went to all three places,
our test bench. The slips differ in their units, in a missing unit and in the
names of the test.

{{% lectures/code %}}

``` r
mean(chol$value)
```

    [1] 136.4333

``` r
labs <- tapply(results$laboratory, results$sample,
               function(x) length(unique(x)))
three <- as.integer(names(labs)[labs == 3])
length(three)
```

    [1] 60

{{% /lectures/code %}}

## The unit travels with the number

A basket of eggs can be weighed or counted. Both answers are honest, and they
look nothing alike. The hospital weighs the cholesterol, and its **mg/dL** means
milligrams in a tenth of a litre of blood. The private laboratory counts
molecules, and its **mmol/L** means thousandths of a mole in a litre, a mole
being a fixed, very large number of molecules. To turn a count into a weight you
need the weight of one, and a quail's egg weighs less than a duck's.

{{% lectures/walkthrough id="1" %}}
What is 5.3 mmol/L of cholesterol in mg/dL?
<!--slot-->

1.  A thousandth of a mole of cholesterol weighs 386.65 mg.

    1 mmol/L = 386.65 mg/L

2.  A decilitre is a tenth of a litre, and holds a tenth of it.

    386.65 / 10 = 38.67 mg/dL

3.  Multiply the private laboratory's result.

    5.3 × 38.67 = 205 mg/dL

{{% lectures/result %}}

The private slip says 205 mg/dL, and the hospital
202.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{mg/dL} = \text{mmol/L} \times \frac{M}{10}$$

\(M\) is the weight of one mole in grams.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
molar_mass <- 386.65  # grams in one mole of cholesterol
per_mmol_chol <- 38.67  # mg/dL in 1 mmol/L: 386.65 / 10
private <- chol$value[chol$laboratory == "private"]
private * per_mmol_chol
```

    [1] 204.951

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Each substance has its own factor. For triglycerides, another fat in blood, it
is 88.57.

A machine also needs each unit spelt one way. A study in 1999 found its authors'
own hospital laboratory writing "G", "GM" and "GS", all for gram.[^1] The
code they described is **UCUM**, the Unified Code for Units of Measure, which
spells units so that a program can read and convert them. Our lists use version 2.2.

<a href="#fig-tubes" class="quarto-xref">Figure 1</a> shows the bench as written and then converted, on an axis where each
step up multiplies.

<figure id="fig-tubes">
<img src="figures/fig-tubes-1.svg" alt="Two panels of dots side by side on a stretched scale. As written, hospital and health centre results lie near 200, private ones near 5, with a few private ones near 200. After conversion all three lie near 200, except a few private results that jump to about 8,000." loading="lazy">
<figcaption>Figure 1: Total cholesterol in the 60 simulated tubes. Converting brings the laboratories together, except for 7 results that fly off.</figcaption>
</figure>

Most of it behaves. The brown triangles are health centre results without a unit,
which we have guessed to be mg/dL, a guess we will have to answer for. And
7 private results have left for the ceiling. Keep an eye on them.

{{% lectures/deeper %}}
When one multiplication is not enough
<!--slot-->

Creatinine, a waste that the kidneys remove, is one more multiplication:
1 mg/dL is 88.4 µmol/L.

HbA1c (glycated haemoglobin), the share of haemoglobin with sugar stuck to it,
is different. Its two
units come from two ways of calibrating the measurement, and they are joined by
an equation with a subtraction in it, fitted by comparing the two:[^2]

A value of 6% becomes about 42 mmol/mol,
where a mole of one thing is counted against a mole of another. Multiplying
alone would be wrong everywhere but at one point. A conversion table belongs to
a test, never to a pair of units.

{{% lectures/code %}}

``` r
percent <- 6
(percent - 2.152) / 0.09148
```

    [1] 42.06384

``` r
10.93 * percent - 23.5
```

    [1] 42.08

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(ggplot2)
bench <- results[results$sample %in% three &
                   results$code %in% c("1001", "CHOL", "KOL"), ]
places <- c(hospital = "Hosp.", private = "Private",
            centre = "Centre")
bench$place <- factor(places[bench$laboratory], levels = places)
bench$mgdl <- ifelse(bench$unit %in% "mmol/L",
                     bench$value * per_mmol_chol, bench$value)
bench$written <- ifelse(is.na(bench$unit),
                        "no unit", "has a unit")
far <- bench$mgdl > 1000
panels <- c("As written", "Converted to mg/dL")
both <- rbind(
  transform(bench, shown = value, panel = panels[1]),
  transform(bench, shown = mgdl, panel = panels[2]))
both <- both[order(both$written), ] # triangles drawn last
set.seed(1) # the same scatter every time
ggplot(both, aes(place, shown, shape = written,
                 colour = written)) +
  geom_jitter(width = 0.2, height = 0, size = 2.4, alpha = 0.7) +
  facet_wrap(~panel, ncol = 2) +
  scale_y_log10(breaks = c(5, 20, 200, 2000, 8000),
                labels = function(x) format(x, big.mark = ",",
                                            trim = TRUE)) +
  scale_shape_manual(
    values = c("has a unit" = 16, "no unit" = 17)) +
  scale_colour_manual(values = c("has a unit" = "#0f7981",
                                 "no unit" = "#8a4b00")) +
  labs(x = NULL, y = "Cholesterol", shape = NULL, colour = NULL) +
  theme(legend.position = "bottom")
```

{{% lectures/then %}}
When one multiplication is not enough
{{% /lectures/then %}}
{{% /lectures/code %}}

## A name is six questions

The names are next. Both the private laboratory and the health centre have a
test coded "GLU", for glucose, the sugar in blood.

The private laboratory's usual range ends at
5.6 mmol/L, about
101
mg/dL, and means a **fasting** sample, taken before breakfast. The health
centre's ends at
140 mg/dL, for
blood taken at any time. (Ranges are as printed on the invented lists.) Put both
in one column and a sugar after lunch stands beside a sugar before breakfast.

LDL (low-density lipoprotein) cholesterol, the part carried by one kind of
particle, has a quieter version of the same trouble. The hospital measures it
directly. The health centre calls its test "LDL hitung", Indonesian for a
calculated one, worked out from the other fats.

So a name has to answer six questions. What was measured? What kind of quantity,
a weight or a count? At one moment, or gathered over a day? In what? Is the
answer a number or a word? And by which method, where that matters?

Those are the six parts of a name in **LOINC**, Logical Observation Identifiers
Names and Codes, a free dictionary of tests and measurements from the
Regenstrief Institute in the United States. Each combination of answers gets its
own code, and only the method may be left empty.[^3] Here is the health
centre's LDL, code 13457-7 in LOINC version 2.83.

{{% lectures/table %}}
<div class="table-scroll">

| Question             | Plain words        | In LOINC           |
|:---------------------|:-------------------|:-------------------|
| What?                | cholesterol in LDL | Cholesterol.in LDL |
| Which quantity?      | weight per volume  | MCnc               |
| When?                | one moment         | Pt                 |
| In what?             | serum or plasma    | Ser/Plas           |
| What kind of answer? | a number           | Qn                 |
| How?                 | calculated         | Calculated         |

</div>
<!--slot-->
One LOINC name, part by part.
{{% /lectures/table %}}

Serum and plasma are the liquid part of blood. The hospital's directly measured
LDL differs in the last row only, and has its own code, 18262-6. Like the
[codes for diseases](/lectures/interoperability/terminology/), these are made to
be compared, so that results from many places can be filed in the right
slot.[^4] First, somebody has to match every laboratory's list to the
dictionary.

{{% lectures/code %}}

``` r
lists[lists$code == "GLU", c("laboratory", "unit", "low", "high")]
```

       laboratory   unit  low  high
    14    private mmol/L  3.9   5.6
    20     centre  mg/dL 70.0 140.0

``` r
terms <- read.csv("../files/terms.csv",
                  colClasses = c(code = "character"))
ldl <- terms[terms$code == "13457-7", c("component", "property",
             "timing", "specimen", "scale", "method")]
rownames(ldl) <- "answer"
t(ldl)
```

              answer              
    component "Cholesterol.in LDL"
    property  "MCnc"              
    timing    "Pt"                
    specimen  "Ser/Plas"          
    scale     "Qn"                
    method    "Calculated"        

{{% /lectures/code %}}

## Twenty-one names to match

Our three lists hold 21 lines. Our extract of LOINC holds
19 blood
tests. A program could take, for each local name, the official name that shares
most words with it, and among equals the shortest.

The lists are invented, so we know the right codes. The program gets 2 right,
8 wrong and leaves
11 blank. Most Indonesian names share
nothing with English ones. And "Kolesterol total" shares one word, "total", with
the official name of HbA1c (glycated haemoglobin, the red protein with sugar
stuck to it), so a cholesterol is filed as a sugar test with a straight face.

The unit helps, because it tells a weight from a count. The usual range helps
more. Suppose the hospital's 9 lines have
been matched by hand. Another laboratory's line is probably the same test as a
hospital line if their ranges agree once written in the same unit.

{{% lectures/walkthrough id="2" %}}
Which hospital test is the private laboratory's "TG"?
<!--slot-->

1.  The private range ends at 1.7 mmol/L. Suppose the test were
    cholesterol, and convert.

    1.7 × 38.67 = 66 mg/dL

2.  The hospital's cholesterol range ends at
    200, so no. Now suppose triglycerides.

    1.7 × 88.57 = 151 mg/dL

{{% lectures/result %}}

The hospital's range for triglycerides ends at
150. TG is triglycerides.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
tg <- lists[lists$code == "TG", ]
tg$high * c(cholesterol = 38.67, triglycerides = 88.57)
```

      cholesterol triglycerides 
           65.739       150.569 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

<a href="#tbl-marks" class="quarto-xref">Table 1</a> marks the ways of matching on the same 12 lines, those
of the private laboratory and the health centre.

{{% lectures/table id="tbl-marks" %}}

<div class="table-scroll">

| Matched by           | Right | Wrong | Blank |
|:---------------------|------:|------:|------:|
| Words of the name    |     0 |     6 |     6 |
| Words and unit       |     4 |     2 |     6 |
| Unit and usual range |    11 |     1 |     0 |

</div>

<!--slot-->
Table 1: The same 12 lines, matched three ways.
{{% /lectures/table %}}

The last row looks like victory. The one miss is "LDL hitung". Its
unit and its range are the hospital's, its name says LDL, and the program files
it as the **directly measured** LDL. Nothing on the screen looks odd, so nobody
will look. A blank would at least have raised a question. A wrong code that looks
right gets believed, added up and sent on.

{{% lectures/takeaway %}}

Matching on unit and usual range got 11 of
12 lines right, and the one it got wrong looked right, which is
worse than a blank.

{{% /lectures/takeaway %}}

That line needs somebody who knows the word "hitung". And our ranges agree
better than real ones would, since we invented them from one another.

{{% lectures/deeper %}}
How close is close enough?
<!--slot-->

The program calls two ranges the same when each limit agrees within 5%. The
choice matters. Rounding alone separates some of them: the private laboratory's
lower limit for HDL (high-density lipoprotein) cholesterol, 1.0 mmol/L, is
38.67 mg/dL against the hospital's 40.

At 1% the program is right 9 times and leaves
2 blank. At 60% several hospital tests fit some lines,
and it leaves 7 blank. We set 5% after seeing the data,
which flatters the method. On new lists it would need to be fixed first and
checked afterwards. Ready-made tools exist, and LOINC has long come with a
mapping program of its own. They suggest; a person still decides.

{{% lectures/code %}}

``` r
strict <- sapply(c(0.01, 0.05, 0.6), function(s) {
  guess <- sapply(rest, by_range, strict = s)
  score(guess, lists$loinc[rest])
})
colnames(strict) <- c("1%", "5%", "60%")
strict
```

          1% 5% 60%
    right  9 11   5
    wrong  1  1   0
    blank  2  0   7

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
blood <- terms$system == "loinc" &
  terms$specimen %in% c("Ser/Plas", "Bld")
loinc <- terms[blood, ]
words <- function(x) {
  w <- strsplit(tolower(x), "[^a-z0-9]+")[[1]]
  w[w != ""]
}
# most shared words wins; among equals the shortest name
by_words <- function(name, codes = loinc) {
  shared <- sapply(codes$display, function(d)
    sum(words(name) %in% words(d)))
  if (max(shared) == 0) return(NA)
  best <- codes[shared == max(shared), ]
  best$code[which.min(nchar(best$display))]
}
score <- function(guess, truth) {
  c(right = sum(guess == truth, na.rm = TRUE),
    wrong = sum(guess != truth, na.rm = TRUE),
    blank = sum(is.na(guess)))
}
first_try <- sapply(lists$name, by_words)
score(first_try, lists$loinc)
```

    right wrong blank 
        2     8    11 

{{% lectures/then %}}
Which hospital test is the private laboratory's "TG"?
{{% /lectures/then %}}

``` r
property <- c("mg/dL" = "MCnc", "g/dL" = "MCnc", "%" = "MFr",
              "mmol/L" = "SCnc", "umol/L" = "SCnc",
              "mmol/mol" = "SFr")
second_try <- mapply(function(name, unit)
  by_words(name, loinc[loinc$property == property[unit], ]),
  lists$name, lists$unit)
per_mmol <- c("1001" = 38.67, "1002" = 38.67, "1003" = 38.67,
              "1004" = 88.57, "1010" = 18.02, "1011" = 18.02)
# a range in another unit, written in the unit of a hospital line
convert <- function(x, unit, test) {
  if (unit == test$unit) return(x)
  if (unit == "mmol/L") return(x * per_mmol[test$code])
  if (unit == "umol/L" && test$code == "1020") return(x / 88.4)
  if (unit == "mmol/mol" && test$code == "1012")
    return((x + 23.5) / 10.93)
  x * NA
}
hospital <- lists[lists$laboratory == "hospital", ]
by_range <- function(i, strict = 0.05) {
  here <- lists[i, ]
  fits <- which(sapply(seq_len(nrow(hospital)), function(j) {
    test <- hospital[j, ]
    a <- convert(c(here$low, here$high), here$unit, test)
    b <- c(test$low, test$high)
    all(is.na(a) == is.na(b)) &&
      all(abs(a / b - 1) < strict, na.rm = TRUE)
  }))
  if (length(fits) != 1) return(NA)
  test <- hospital[fits, ]
  if (here$unit == test$unit) return(test$loinc)
  what <- sub("\\^\\^.*", "", loinc$component)
  loinc$code[what == what[loinc$code == test$loinc] &
               loinc$property == property[here$unit] &
               loinc$method == ""]
}
rest <- which(lists$laboratory != "hospital")
third_try <- sapply(rest, by_range)
truth <- lists$loinc[rest]
marks <- rbind(words = score(first_try[rest], truth),
               and_unit = score(second_try[rest], truth),
               unit_range = score(third_try, truth))
marks
```

               right wrong blank
    words          0     6     6
    and_unit       4     2     6
    unit_range    11     1     0

``` r
missed <- rest[which(third_try != lists$loinc[rest])]
data.frame(lists[missed, c("laboratory", "name", "loinc")],
           guess = third_try[which(rest %in% missed)])
```

       laboratory       name   loinc   guess
    19     centre LDL hitung 13457-7 18262-6

{{% lectures/then %}}
How close is close enough?
{{% /lectures/then %}}
{{% /lectures/code %}}

## What the values give away

The health centre's "202" has company.
46 of the 2,343 results arrive with no
unit, all from the health centre.

Sometimes the number itself gives the unit away.
17 of the bare results are total cholesterol, from
131 to
236. Read as mmol/L, even the smallest would
be 5,066 mg/dL, many
times the highest that the hospital reports,
287. The two readings cannot be
confused.

Glucose is another matter. Its factor is about 18, so a very low sugar in mg/dL
can be the same figure as a very high one in mmol/L, so a bare "30" could be either.
Our 9 bare glucose results are all large, from
76 to
151, and read easily as mg/dL. A rule built on
them would fail on exactly the patient for whom it matters.

Now the results on the ceiling. Their unit was there, neatly written, and false.
<a href="#fig-month" class="quarto-xref">Figure 2</a> shows every cholesterol the private laboratory sent, simulated like
the rest.

<figure id="fig-month">
<img src="figures/fig-month-1.svg" alt="Dots by month from January to October. In every month but March they cluster between 3 and 8. In March all of them lie between about 135 and 245, far to the right." loading="lazy">
<figcaption>Figure 2: The private laboratory, simulated, 139 cholesterol results, all labelled mmol/L. In one month the numbers are of another size.</figcaption>
</figure>
{{% lectures/keynumber %}}
40
<!--slot-->

times as high, on average, were the private laboratory's cholesterol numbers in
March than in its other months, under the same unit.

{{% /lectures/keynumber %}}

That is close to 38.67, a strong hint that in March the laboratory
sent mg/dL and went on writing mmol/L. It is only a hint, so we do not rewrite
the 15 results ourselves. We ask the laboratory and write down
who said what, and when. If they confirm it, we keep each value as sent and put
the corrected one beside it, because a repair made in silence cannot be checked,
or explained to a doctor who saw the old number. After that we draw this picture
every month.

{{% lectures/code %}}

``` r
bare <- results[is.na(results$unit), ]
table(results$laboratory[is.na(results$unit)])
```

    centre 
        46 

``` r
table(bare$code)
```

    GLU  HB KOL LDL 
      9  10  17  10 

``` r
sapply(split(bare$value, bare$code), range)
```

         GLU   HB KOL LDL
    [1,]  76 12.1 131 101
    [2,] 151 14.4 236 181

``` r
other <- format(as.Date(results$date), "%m") != "03"
range(results$value[results$code == "CHOL" & other])
```

    [1] 2.8 7.9

``` r
sent <- results[results$code == "CHOL", ]
month <- as.integer(format(as.Date(sent$date), "%m"))
sent$month <- factor(month.abb[month],
                     levels = rev(month.abb[1:10]))
sent$march <- month == 3
ggplot(sent, aes(value, month, colour = march, shape = march)) +
  geom_point(size = 2.2, alpha = 0.7) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00"),
                      guide = "none") +
  scale_shape_manual(values = c(16, 17), guide = "none") +
  labs(x = "Value sent, labelled mmol/L", y = NULL)
```

``` r
middle <- tapply(sent$value, sent$march, median)
middle
```

    FALSE  TRUE 
      5.1 201.0 

``` r
ratio <- mean(sent$value[sent$march]) /
  mean(sent$value[!sent$march])
ratio
```

    [1] 39.60532

{{% /lectures/code %}}

## The same code still does not promise the same number

Once we set aside the March tubes and those with a missing unit and convert the
rest, every result has a true unit and a true code. That lets us see whether the
three slips agree.

<figure id="fig-gaps">
<img src="figures/fig-gaps-1.svg" alt="Two rows of dots, private laboratory and health centre, showing differences from the hospital in mg/dL. Both scatter around zero, mostly within 5, a few as far as 13." loading="lazy">
<figcaption>Figure 3: The same blood, 48 simulated tubes: how far each result lies from the hospital result for that tube.</figcaption>
</figure>

Nearly. In <a href="#fig-gaps" class="quarto-xref">Figure 3</a> a typical difference from the hospital is about
4 mg/dL and the largest is 13.
The printed upper limit is 200 mg/dL at the hospital and 5.2 mmol/L at the
private laboratory.

For 3 of the 48 tubes, one slip shows the
result above its limit and another does not, although the blood is the same.

Our invented laboratories differ only by chance and rounding. Real ones may also
differ steadily, by machine and method, and laboratory scientists work to
harmonise them.[^5] A shared code tells us that two results answer the
same question and leaves open whether their numbers will agree.

{{% lectures/deeper %}}
What rounding throws away
<!--slot-->

The private laboratory writes cholesterol with one decimal. One step of that
decimal is 3.9 mg/dL, so a converted value can be
off by about half a step before any machine has erred. Converting cannot give
back digits that were never written. That is one reason to convert when you
compare, and to store what was sent.

A slip that says 5.3 stands for anything from
203 to 207 mg/dL.

{{% lectures/code %}}

``` r
0.1 * per_mmol_chol
```

    [1] 3.867

``` r
(5.3 + c(-0.05, 0.05)) * per_mmol_chol
```

    [1] 203.0175 206.8845

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
wide <- reshape(bench[c("sample", "laboratory", "mgdl")],
                idvar = "sample", timevar = "laboratory",
                direction = "wide")
doubt <- bench$sample[is.na(bench$unit) | far |
  (bench$laboratory == "private" &
     format(as.Date(bench$date), "%m") == "03")]
clean <- wide[!wide$sample %in% doubt, ]
gap <- data.frame(
  who = rep(c("Private", "Health centre"), each = nrow(clean)),
  gap = c(clean$mgdl.private, clean$mgdl.centre) -
    rep(clean$mgdl.hospital, 2))
tapply(abs(gap$gap), gap$who, median)
```

    Health centre       Private 
            3.000         3.983 

``` r
max(abs(gap$gap))
```

    [1] 13.182

``` r
set.seed(1)
ggplot(gap, aes(gap, who)) +
  geom_vline(xintercept = 0, linewidth = 0.5) +
  geom_jitter(height = 0.2, width = 0, size = 2, alpha = 0.6) +
  scale_y_discrete(labels = function(x) sub(" ", "\n", x)) +
  labs(x = "Difference from the hospital (mg/dL)", y = NULL)
```

``` r
raw <- reshape(bench[c("sample", "laboratory", "value")],
               idvar = "sample", timevar = "laboratory",
               direction = "wide")
raw <- raw[raw$sample %in% clean$sample, ]
above <- (raw$value.hospital > 200) + (raw$value.private > 5.2) +
  (raw$value.centre > 200)
table(above)
```

    above
     0  1  2  3 
    26  2  1 19 

{{% lectures/then %}}
What rounding throws away
{{% /lectures/then %}}
{{% /lectures/code %}}

## Three lists became one

Two results are the same result when they answer the same six questions about
the same sample, in the same unit, by methods that agree closely enough for the
use in hand. With a shared code, a shared unit and a person to check, our three
lists can become one.

How much to repair when results arrive is argued over. One side
says that a cholesterol of 202 with no unit is obviously mg/dL, and
that a record full of blanks helps no doctor. The other says that the March
results also looked obvious, until somebody drew them. A workable middle shows
the guess, labelled as a guess, and keeps the original.

So we keep what arrived. The standard code and unit go beside the original name,
code, number and unit, which stay as they were, so that a wrong match can be
redone. Our private slip, kept that way, looks like this.

    {
      "loinc": "14647-2",
      "as_sent": {
        "lab": "private",
        "code": "CHOL",
        "name": "Cholesterol",
        "value": 5.3,
        "unit": "mmol/L"
      },
      "mg_dL": 205
    }

We ask the laboratory to do the matching, since it knows whether its LDL is
measured or calculated, which the receiver can only guess. It can also be wrong.
In a survey that few invited laboratories in the United States and Canada
answered, 54 of the 275 LOINC codes reported for common tests were
incorrect.[^6]

So we keep what was sent beside the code, and no match counts until somebody has
checked a sample of them and signed for it. The records officer picks up the
telephone, asks for the private laboratory and says, "About March."

{{% lectures/code %}}

``` r
p <- chol[chol$laboratory == "private", ]
kept <- list(
  loinc = lists$loinc[lists$laboratory == "private" &
                        lists$code == p$code],
  as_sent = list(lab = p$laboratory, code = p$code,
                 name = p$name, value = p$value,
                 unit = p$unit),
  mg_dL = round(p$value * per_mmol_chol))
```

{{% /lectures/code %}}

[^1]: Schadow G, McDonald CJ, Suico JG, Föhring U, Tolxdorff T (1999).
    Units of measure in clinical information systems. *Journal of the American
    Medical Informatics Association*. <https://doi.org/10.1136/jamia.1999.0060151>

[^2]: NGSP. IFCC standardization of HbA1c, the master equation between the
    two units. <https://ngsp.org/ifcc.asp>

[^3]: Bodenreider O, Cornet R, Vreeman DJ (2018). Recent developments
    in clinical terminologies: SNOMED CT, LOINC, and RxNorm. *Yearbook of
    Medical Informatics*. <https://doi.org/10.1055/s-0038-1667077>. This material
    contains content from LOINC (<https://loinc.org>). LOINC is copyright
    Regenstrief Institute, Inc. and the Logical Observation Identifiers Names and
    Codes (LOINC) Committee and is available at no cost under the license at
    <https://loinc.org/license>. LOINC is a registered United States trademark of
    Regenstrief Institute, Inc.

[^4]: McDonald CJ, Huff SM, Suico JG, et al. (2003). LOINC, a universal
    standard for identifying laboratory observations: a 5-year update. *Clinical
    Chemistry*. <https://doi.org/10.1373/49.4.624>

[^5]: Miller WG, Myers GL, Lou Gantzer M, et al. (2011). Roadmap for
    harmonization of clinical laboratory measurement procedures. *Clinical
    Chemistry*. <https://doi.org/10.1373/clinchem.2011.164012>

[^6]: Stram M, Seheult J, Sinard JH, et al. (2020). A survey of LOINC code
    selection practices among participants of the College of American
    Pathologists coagulation and cardiac markers proficiency testing programs.
    *Archives of Pathology & Laboratory Medicine*.
    <https://doi.org/10.5858/arpa.2019-0276-OA>
