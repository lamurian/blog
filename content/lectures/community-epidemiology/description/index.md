---
title: Who, Where, When
description: >-
  Ten years of dengue in Indonesia, turned from a pile of counts into three
  questions: who, where and when. And why small places so often look the worst,
  or the best.
date: 2025-01-25T00:00:00.000Z
weight: 40
tags:
  - epidemiology
  - dengue
  - r
math: true
aliases:
  - /lectures/comm-epid/description/
  - /lectures/comm-epid/description/slide/
params:
  kind: lecture
---


The district health officer drops a printout on your desk. It is thick.
"Dengue," says the officer. "Ten years of it, for the whole country. Before I
ask what is coming to our district, tell me what it usually does."

Dengue is a viral illness that mosquitoes pass from person to person. The
printout holds the cases reported in Indonesia from 2015 to
2024: one number for each of
33 provinces in each month.[^1] These are
real reports. They describe provinces, not our district.

{{% lectures/code %}}

``` r
dengue <- read.csv("../../data/dengue.csv")
nrow(dengue)
```

    [1] 3960

``` r
length(unique(dengue$province))
```

    [1] 33

``` r
sum(dengue$cases, na.rm = TRUE)
```

    [1] 1267837

{{% /lectures/code %}}

## A table nobody can read

Reading it goes badly. Aceh, January 2015:
180. February: 142. There are
3,960 such lines. Adding them all up gives
1.27 million reported cases, which
is true and answers nothing.

A **reported** case is one where somebody fell ill, went for care, was
recognised as dengue and was written down, and the report travelled all the way
up. Many infections never get that far, and the share that does can differ from
province to province.

Epidemiologists ask three things of such a pile: who falls ill, where, and when.
This is **descriptive epidemiology**, often called *person, place and time*. It
does not say why. It says where to look. We start with time.

## When: two holes and a wave

Add the provinces together, one month at a time, and lay the ten years end to
end.

<figure id="fig-time">
<img src="figures/fig-time-1.svg" alt="Line of reported dengue cases by month from 2015 to 2024, all provinces together. It rises and falls in waves, with high peaks in early 2015, 2016, 2019 and 2024, the highest about 32,000 cases in a month, and low years in 2017, 2018 and 2021. The line is broken at February 2016 and September 2020." loading="lazy">
<figcaption>Figure 1: Reported dengue in Indonesia comes in waves. The two grey bands are months for which there is no figure.</figcaption>
</figure>

<a href="#fig-time" class="quarto-xref">Figure 1</a> comes in waves. The calendar year with the most reported cases is
2024, with
256,948; in
2018 there were
65,591.

Now find the two breaks in the line. February 2016 and September 2020 are empty
for every province. Dengue did not stop; the source simply has no figure. An
empty box and a zero look alike on a tired afternoon, and mean opposite things.
So we leave holes: no zero, and no bridge drawn across. Holes change averages
too.

{{% lectures/walkthrough id="1" %}}
What is a typical February?
<!--slot-->

1.  Ten years should give ten Februaries. We have
    9, because
    2016 is missing.

2.  Add up the ones we have.

    20,164 + 8,668 + 5,061 + 24,017 + 19,693 + 4,472 + 11,849 + 10,862 + 29,411 =
    134,197

3.  Divide by the number of Februaries in that sum, not by ten.

    134,197 / 9 =
    14,911

{{% lectures/result %}}

A typical February brought about
14.9 thousand reported cases. Had we
counted the hole as zero and divided by ten, we would have said
13.4 thousand, and been too low.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
feb <- monthly["2", ]
feb
```

     2015  2016  2017  2018  2019  2020  2021  2022  2023  2024 
    20164    NA  8668  5061 24017 19693  4472 11849 10862 29411 

``` r
mean(feb, na.rm = TRUE)      # the Februaries we have
```

    [1] 14910.78

``` r
sum(feb, na.rm = TRUE) / 10  # the hole taken for a zero
```

    [1] 13419.7

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Some holes do not announce themselves. For December 2016 the table shows
exactly zero in 7 provinces. West Nusa Tenggara
reported 72 cases that September, then 0,
0 and 0. These may well be reports that never
arrived. We cannot tell, so we keep them and remember that the end of 2016 is
probably too low. Bali shows 0 for December 2019, between
96 and 800. In surveillance,
[silence is not zero](/lectures/community-epidemiology/surveillance/).

### Stack the years

To see the season, stack the years. The high months sit around New Year, so we
start each line in July, not to cut a wave in half. July
to June is a **dengue year**.

<figure id="fig-season">
<img src="figures/fig-season-1.svg" alt="Nine lines of monthly reported dengue cases, one for each dengue year from 2015-16 to 2023-24, running from July to June. A thick middle line, the median, is lowest around September and October and highest in January. The year 2023-24 climbs far above it, to about 32,000 in March. The year 2017-18 stays low and nearly flat." loading="lazy">
<figcaption>Figure 2: Each thin line is one dengue year, July to June; the thick one marks the middle value of each month (the median). Heights differ enormously. Gaps are missing months.</figcaption>
</figure>

In 7 of the 9 complete dengue years in
<a href="#fig-season" class="quarto-xref">Figure 2</a>, the busiest month fell between January and March. Not always:
2020-21 stayed low and peaked in May, and 2022-23 was
already high in July.

{{% lectures/keynumber %}}
2.7
<!--slot-->

times as many cases were reported in an average January as in an average
October, over the whole country.

{{% /lectures/keynumber %}}

Mosquitoes breed in standing water, and in much of Indonesia the turn of the
year is wet. That fits, but this table holds no rainfall, so we have not shown
it. The officer should be ready before the year ends. How high the next wave
will be, these pictures cannot say. A study of national records of severe dengue
lists peaks in 1973, 1988, 1998, 2009 and 2016.[^2] High years return, at
uneven gaps.

{{% lectures/deeper %}}
Calendar year or dengue year, and what to do with holes
<!--slot-->

A surveillance office may count in calendar years. For a disease whose season
straddles New Year, an **epidemic year** that starts in the quiet months keeps
each wave whole. The starting month is a choice: take it near the usual low
point, say which you took, and keep it.

{{% lectures/table %}}
<div class="table-scroll">

| Year |   Cases | Dengue year |   Cases |
|:-----|--------:|:------------|--------:|
| 2016 | 172,055 | 2015-16     | 153,081 |
| 2017 |  68,364 | 2016-17     | 101,599 |
| 2018 |  65,591 | 2017-18     |  55,746 |
| 2019 | 138,126 | 2018-19     | 138,772 |
| 2020 | 105,560 | 2019-20     | 119,845 |
| 2021 |  73,518 | 2020-21     |  51,643 |
| 2022 | 143,266 | 2021-22     | 118,748 |
| 2023 | 114,720 | 2022-23     | 124,250 |
| 2024 | 256,948 | 2023-24     | 230,312 |

</div>
<!--slot-->
Reported dengue, by calendar year and by the dengue year that ends in it. 2016 and 2020, and the dengue years 2015-16 and 2020-21, have 11 months.
{{% /lectures/table %}}

The two ways of counting can disagree widely: the calendar year 2017 had
68,364 cases, the dengue year 2016-17 had
101,599, because it holds the high second half of 2016.

The national season also hides differences between places. Taken province by
province, 29 of 33 have their
busiest month, on average, in January or February, and the others at other
times.

We did not fill the holes. A total for a year with 11 months is too low, and is
best labelled so. For averages, use the months that exist. Guessing a missing
month from its neighbours is possible, but then it is an estimate and must be
shown as one.

{{% lectures/code %}}

``` r
by_wave <- tapply(full$cases, full$wave, sum, na.rm = TRUE)
by_year <- colSums(monthly, na.rm = TRUE)[names(by_wave)]
months <- tapply(!is.na(full$cases), full$wave, sum)
cbind(by_year, by_wave, months)
```

         by_year by_wave months
    2016  172055  153081     11
    2017   68364  101599     12
    2018   65591   55746     12
    2019  138126  138772     12
    2020  105560  119845     12
    2021   73518   51643     11
    2022  143266  118748     12
    2023  114720  124250     12
    2024  256948  230312     12

``` r
usual <- aggregate(cases ~ province + month, dengue, mean)
top_month <- sapply(split(usual, usual$province),
                    function(x) x$month[which.max(x$cases)])
table(top_month)
```

    top_month
     1  2  4  9 11 
    23  6  2  1  1 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# one row a month, one column a year, all provinces added up
monthly <- tapply(dengue$cases,
                  list(dengue$month, dengue$year), sum)
monthly[1:3, c("2015", "2016", "2017")]
```

       2015  2016  2017
    1 21267 29672 12675
    2 20164    NA  8668
    3 14884 27005  7870

``` r
colSums(monthly, na.rm = TRUE)
```

      2015   2016   2017   2018   2019   2020   2021   2022   2023   2024 
    129689 172055  68364  65591 138126 105560  73518 143266 114720 256948 

``` r
library(ggplot2)
timeline <- data.frame(
  date = seq(as.Date("2015-01-01"), by = "month",
             length.out = length(monthly)),
  cases = as.vector(monthly))
holes <- timeline$date[is.na(timeline$cases)]
ggplot(timeline, aes(date, cases / 1000)) +
  annotate("rect", xmin = holes - 25, xmax = holes + 25,
           ymin = 0, ymax = Inf, fill = "#b9bcbf") +
  geom_line(colour = "#0f7981", linewidth = 0.7) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  expand_limits(y = 0) +
  labs(x = NULL, y = "Cases a month (thousands)")
```

{{% lectures/then %}}
What is a typical February?
{{% /lectures/then %}}

``` r
dec16 <- subset(dengue, year == 2016 & month == 12)
sum(dec16$cases == 0)
```

    [1] 7

``` r
wnt <- subset(dengue, province == "West Nusa Tenggara" &
                year == 2016 & month >= 9)
wnt$cases
```

    [1] 72  0  0  0

``` r
# Bali: November 2019, December 2019, January 2020
bali_end <- subset(dengue, province == "Bali" &
  ((year == 2019 & month >= 11) |
     (year == 2020 & month == 1)))$cases
bali_end
```

    [1]  96   0 800

``` r
long <- data.frame(year = rep(2015:2024, each = 12),
                   month = rep(1:12, 10),
                   cases = as.vector(monthly))
# a "dengue year" runs from July to June
long$wave <- long$year + (long$month >= 7)
long$turn <- (long$month - 7) %% 12 + 1  # 1 is July
full <- subset(long, wave %in% 2016:2024)
typical <- rowMeans(monthly, na.rm = TRUE)
round(typical)
```

        1     2     3     4     5     6     7     8     9    10    11    12 
    17778 14911 15075 13105 12575 10210  8627  7352  6706  6604  7655  8346 

``` r
peak <- sapply(split(full, full$wave),
               function(x) x$month[which.max(x$cases)])
peak
```

    2016 2017 2018 2019 2020 2021 2022 2023 2024 
       1    1    1    1    2    5    1    7    3 

``` r
middle <- aggregate(cases ~ turn, full, median)
ggplot(full, aes(turn, cases / 1000, group = wave)) +
  geom_line(colour = "#b9bcbf", linewidth = 0.6) +
  geom_line(data = middle, aes(group = 1),
            colour = "#0f7981", linewidth = 1.6) +
  geom_line(data = subset(full, wave == 2024),
            colour = "#8a4b00", linewidth = 1) +
  geom_line(data = subset(full, wave == 2018),
            colour = "#161c26", linetype = "dashed") +
  annotate("text", x = 9.4, y = 34.5, label = "2023-24",
           colour = "#8a4b00", hjust = 0) +
  annotate("text", x = 8.7, y = 1, label = "2017-18", hjust = 0) +
  annotate("text", x = 10.3, y = 19, label = "median",
           colour = "#0f7981", hjust = 0) +
  scale_x_continuous(breaks = seq(1, 11, 2),
                     labels = month.abb[c(7, 9, 11, 1, 3, 5)]) +
  expand_limits(y = 0) +
  labs(x = NULL, y = "Cases a month (thousands)")
```

{{% lectures/then %}}
Calendar year or dengue year, and what to do with holes
{{% /lectures/then %}}
{{% /lectures/code %}}

## Where: the biggest is not the worst

"So where is it worst?" Sort the provinces by their count and West Java comes
first. But West Java is also home to
48
million people. More people, more cases: that is arithmetic, not danger. As in
[Count, Then Divide](/lectures/community-epidemiology/frequency/), we divide by the number of
people and by the time we watched them. The result is a **rate**: here, reported
cases for every 100,000 people in a year.

{{% lectures/walkthrough id="2" %}}
Is dengue worse in West Java or in Bali?
<!--slot-->

1.  Count the reported cases of ten years.

    West Java 258,035; Bali 84,069

2.  Count the people.

    West Java 48.4 million; Bali
    4.4 million

3.  Count the time. We have 118 months with a figure.

    118 / 12 = 9.83 years

4.  Divide the cases by the people and the years, then multiply by 100,000.

    West Java: 54 a year

    Bali: 192 a year

{{% lectures/result %}}

West Java reported 3.1 times as many cases, yet
the rate in Bali was 3.6 times as high.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
wj <- places[places$province == "West Java", ]
bali <- places[places$province == "Bali", ]
rbind(wj, bali)
```

        province population  cases      rate
    33 West Java   48437000 258035  54.17521
    17      Bali    4444000  84069 192.38051

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The officer needs both: counts to plan beds and staff, rates to see where risk
is highest.

{{% lectures/table id="tbl-rank" %}}

<div class="table-scroll">

| Most cases (thousands) | Highest rate (per 100,000 a year) |
|:-----------------------|:----------------------------------|
| West Java (258)        | Bali (192)                        |
| East Java (146)        | East Kalimantan (141)             |
| Central Java (95)      | North Sulawesi (78)               |
| Bali (84)              | Central Kalimantan (74)           |
| Jakarta (71)           | Riau Islands (74)                 |

</div>

<!--slot-->
Table 1: Only Bali is among the first five both by count and by rate.
{{% /lectures/table %}}

<a href="#fig-map" class="quarto-xref">Figure 3</a> puts each province of <a href="#tbl-rank" class="quarto-xref">Table 1</a> roughly in its place, as a square.
The drawing is ours, not to scale.

<figure id="fig-map">
<img src="figures/fig-map-1.svg" alt="A map of Indonesia made of 33 squares, one for each province, each with its yearly rate of reported dengue. The darkest are Bali with 192 and East Kalimantan with 141. Most squares lie between 30 and 75. West Java has 54 and Central Java 29. In the far east Maluku has 11 and Papua 16." loading="lazy">
<figcaption>Figure 3: Reported dengue cases per 100,000 people a year, 2015 to 2024. One square is one province, wherever its size. Population of 2016.</figcaption>
</figure>

Bali is darkest, then East Kalimantan. Maluku and Papua, in the far east, are
lowest. That study of severe dengue also had Bali highest, West Java with the
most cases and Papua low.

A low rate can mean little dengue, or that fewer of the ill reach a clinic, a
test and a report. This table cannot separate the two. And each province has
one population for all ten years, that of 2016, the last in the source.
Populations mostly grew, so these rates are a little too high, above all for
later years.

{{% lectures/takeaway %}}

A count tells you how much work there is. A rate tells you how likely somebody
living there is to become one of the reported cases.

{{% /lectures/takeaway %}}

A student who has to write such a rate in a report needs a little more.

{{% lectures/deeper %}}
For a report: the rate, its interval and the sentence
<!--slot-->

A rate divides new cases by the time that the people at risk were watched.
When nobody follows each person, the population times the length of the period
stands in for that **person-time**:

$$\text{rate} = \frac{\text{cases}}{\text{population} \times \text{years}}$$

Multiply by 100,000 to read it as cases per 100,000 a year. This asks that the
cases come from the people counted below the line, that the definition of a case
stays the same, and that the population is about right for the period. Here all
three are shaky: visitors fall ill in Bali too, ways of diagnosing may have
changed, and the population is of one year.

An interval for a count assumes that cases arise independently at a steady rate
(a **Poisson** model).

For Bali the 95% confidence interval runs from 191 to
194 per 100,000 a year. That is very narrow and must not
impress anybody. It covers only the luck of a Poisson count. It says nothing
about cases that were never reported, and dengue cases are far from
independent. They come in waves: apart from zeros, Bali had from
39 to
3,414 cases in a month.

A sentence for a report: "From 2015 to 2024 (118 months
with data), Bali reported 84,069 dengue cases, or
192 per 100,000 people a year (95% confidence interval
191 to 194, Poisson), using its population of
2016. Rates are not adjusted for age." Name the source, the case definition and the
missing months. The source here says only "total" cases, without saying how each
was confirmed.

{{% lectures/code %}}

``` r
years_at_risk <- bali$population * years / 1e5
bali_ci <- poisson.test(bali$cases, years_at_risk)$conf.int
bali_ci
```

    [1] 191.0822 193.6854
    attr(,"conf.level")
    [1] 0.95

``` r
raw <- dengue$cases[dengue$province == "Bali"]
range(raw[raw > 0], na.rm = TRUE)
```

    [1]   39 3414

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
years <- sum(!is.na(monthly)) / 12  # only months with a figure
places <- aggregate(cases ~ province + population,
                    dengue, sum)
places$rate <- places$cases / (places$population * years) * 1e5
years
```

    [1] 9.833333

``` r
head(places[order(-places$rate), ], 5)
```

                 province population cases      rate
    17               Bali    4444000 84069 192.38051
    18    East Kalimantan    4479000 62264 141.36933
    9      North Sulawesi    2453000 18866  78.21346
    10 Central Kalimantan    2471000 18068  74.35952
    8        Riau Islands    2124000 15501  74.21718

{{% lectures/then %}}
Is dengue worse in West Java or in Bali?
{{% /lectures/then %}}

``` r
spots <- unique(dengue[, c("province", "column", "row")])
map <- merge(places, spots)
map$band <- cut(map$rate, c(0, 35, 50, 70, 100, Inf),
                c("under 35", "35-50", "50-70",
                  "70-100", "over 100"))
shade <- c("#e3f1f2", "#b5dadd", "#7cbcc1", "#2f9299", "#0a4f55")
names(shade) <- levels(map$band)
map$ink <- ifelse(map$rate > 70, "white", "#161c26")
isles <- data.frame(
  column = c(3.2, 2.6, 6.8, 10.7, 13.4, 9),
  row = c(1, 8, 2, 2, 6.1, 9),
  name = c("Sumatra", "Java", "Kalimantan", "Sulawesi",
           "Maluku,\nPapua", "Bali and east"))
ggplot(map, aes(column, row)) +
  geom_tile(aes(fill = band), colour = "white", linewidth = 1) +
  geom_text(aes(label = round(rate), colour = ink)) +
  geom_text(data = isles, aes(label = name), lineheight = 0.9) +
  scale_fill_manual(values = shade, name = NULL) +
  scale_colour_identity() +
  scale_y_reverse() +
  coord_fixed(clip = "off") +
  guides(fill = guide_legend(nrow = 2)) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank(),
        legend.key.size = grid::unit(0.9, "lines"))
```

{{% lectures/then %}}
For a report: the rate, its interval and the sentence
{{% /lectures/then %}}
{{% /lectures/code %}}

## Who: a question this table cannot answer

"And who gets it? Children?" Here the table is silent: it has no ages and no
sexes. No arithmetic can bring out what was never written down, and saying so is
part of the answer.

To see what "who" looks like we need a list with one line for each case. We have
one from our own district. It is **simulated**, so its patients are nobody, and
it is not about dengue. It holds 5,387 cases of watery diarrhoea
seen from 2022 to 2024 at the eight puskesmas, the public health centres that
each serve a subdistrict.

Children under five are 44% of them. That is a share
of the patients, not a risk: for a risk we must know how many children of that
age live in the district, and our table of villages does not say. It does say
how many people there are, and how many are adults.

{{% lectures/table id="tbl-who" %}}

<div class="table-scroll">

| Age         | Cases, 2022 to 2024 | Per 1,000 people a year |
|:------------|--------------------:|------------------------:|
| Under 18    |               3,416 |                     130 |
| 18 to 44    |               1,433 |                      39 |
| 45 and over |                 538 |                      22 |

</div>

<!--slot-->
Table 2: Simulated district: children come with watery diarrhoea far more often than adults.
{{% /lectures/table %}}

For their numbers, children under 18 came about
4 times as
often as adults (<a href="#tbl-who" class="quarto-xref">Table 2</a>). Among adults, women and men hardly differ:
32.0 and 32.4 cases per 1,000 a
year. "Came" is the honest verb. A worried parent may bring a child for
something that an adult would sit out at home.

{{% lectures/code %}}

``` r
cases <- read.csv("../../data/cases.csv")        # simulated
villages <- read.csv("../../data/villages.csv")  # simulated
district <- read.csv("../../data/district.csv")  # simulated
nrow(cases)
```

    [1] 5387

``` r
head(cases[, c("village", "age", "sex", "visit")], 4)
```

      village age    sex      visit
    1       6   2 female 2022-01-03
    2       9   0 female 2022-01-03
    3      19  24   male 2022-01-03
    4      14   2   male 2022-01-03

``` r
mean(cases$age < 5)
```

    [1] 0.4438463

``` r
cuts <- c(0, 18, 45, Inf)
group <- c("Under 18", "18 to 44", "45 and over")
sick <- table(cut(cases$age, cuts, group, right = FALSE))
live <- table(cut(district$age, cuts, group, right = FALSE))
# children: everybody in the villages who is not an adult
live["Under 18"] <- sum(villages$people) - nrow(district)
per_year <- sick / live / 3 * 1000
round(cbind(sick, live, per_year))
```

                sick  live per_year
    Under 18    3416  8750      130
    18 to 44    1433 12255       39
    45 and over  538  8144       22

``` r
adults <- cases$sex[cases$age >= 18]
by_sex <- table(adults) / table(district$sex) / 3 * 1000
round(by_sex, 1)
```

    adults
    female   male 
      32.0   32.4 

{{% /lectures/code %}}

## Small villages shout

Back to "where", much closer. The officer wants the villages ranked for
December 2024, the latest month on the simulated list, to send a team to the
worst. That month brought 6.4 cases for every 1,000 people. One
village had 27.8, and 16 villages had none.
Worst and best, surely.

Think of coins first. Three heads in four tosses would surprise nobody. Three
hundred in four hundred would be very strange. Small numbers swing widely by
luck alone.

{{% lectures/walkthrough id="3" %}}
How far can a few cases move a small village?
<!--slot-->

1.  Take the rate of the whole district that month.

    186 / 29,149 =
    6.4 per 1,000

2.  The village at the top has 180 people. At the district's
    rate it would expect about one case.

    180 × 6.4 / 1,000 =
    1.1

3.  It had 5.

    5 / 180 × 1,000 =
    27.8 per 1,000

4.  See what a single case is worth here, and in the largest village, of
    613 people.

    5.6 per 1,000, against
    1.6

{{% lectures/result %}}

A handful of cases can carry a small village to the top of the table.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

December is no oddity. In 25 of the 36 months,
the village at the top was one of the 48 smaller ones. A smaller village also
had no case in 35% of its months, a larger one
in 19%.

How far might chance alone carry a village of a given size? A **funnel plot**
draws that.[^3] Each village is a dot, its size across and its rate upward,
and the flat line is the district's rate. If every village had the same risk,
about 95 in 100 would fall within the inner curves and about 998 in 1,000 within
the outer. The curves stand wide apart for small villages and close in for big
ones, like a funnel on its side.

<figure id="fig-funnel">
<img src="figures/fig-funnel-1.svg" alt="Two funnel plots, side by side, of cases of watery diarrhoea per 1,000 people a month against the number of people in a village. In December 2024 the dots spread from 0 to 28, widest among the smaller villages, and only two lie outside the inner curves, none outside the outer ones. Over all 36 months the dots lie between 2 and 8, the curves are much narrower, and 24 dots fall outside the inner ones, above and below." loading="lazy">
<figcaption>Figure 4: Simulated district. In one month the villages scatter widely and luck explains nearly all of it. Over three years the funnel closes and real differences show (triangles lie outside the inner curves).</figcaption>
</figure>

In the left panel of <a href="#fig-funnel" class="quarto-xref">Figure 4</a>, 2 villages
lie outside the inner curves, where luck alone would put one or two. The village
at the top of December is one of them. Yet over all three years its rate ranks
19th of
96. A team chosen on December alone would mostly have been
chasing luck.

The right panel uses all 36 months. The funnel closes in, and
24 dots fall outside the inner curves where about
4 would by luck. Differences that luck does not explain
appear. All
14 villages below the curves are more than 8 km from their health
centre. Villages that far out recorded
48 cases per 1,000
people a year, nearer ones
67. Are people out
there ill less often, or do they only come less often? The list cannot say.

{{% lectures/takeaway %}}

Before ranking small places, ask how far chance alone could move them.

{{% /lectures/takeaway %}}

A dot outside is a reason to look, not a verdict, and a sudden jump in one
village still deserves a visit, as
[The Monday Report](/lectures/community-epidemiology/surveillance/) will show. Dengue
provinces are another matter: with millions of people, luck hardly moves them,
and nearly every one falls outside such curves.

{{% lectures/deeper %}}
How the curves are drawn, and why provinces break the funnel
<!--slot-->

If every place had the district's (or country's) rate <span class="lc-nowrap">\(r\),</span> place \(i\) with
\(n_i\) people would expect

$$E_i = r \times n_i$$

cases in the period. The curves are the points that a Poisson count with that
expectation passes only rarely (2.5% or 0.1% on each side), divided by
<span class="lc-nowrap">\(n_i\).</span> Counts are whole numbers, so the drawn curves are smoothed. With
96 villages, a few outside the inner curves are expected even when nothing
differs. A dot outside is a reason to look, not a verdict. We also drew the line at 8 km
after seeing which villages stood out, so take the pattern with distance as a
lead to check.

The interval for the top village of December, 5 cases among
180 people, shows the trap of picking a winner.

It runs from 9 to 65 per 1,000 in
the month, and leaves out the district's 6.4. But we chose this
village because it was the highest of 96, and the interval knows
nothing about that.

The model takes cases to be independent. For provinces it fails completely.

32 of 33 provinces lie
outside the inner curves, and 32 outside
the outer. The spread between provinces is about 11,000 times what a Poisson
model expects.

{{% lectures/table %}}
<div class="table-scroll">

| Province  | Rate | Luck would allow |
|:----------|-----:|-----------------:|
| West Java |   54 |     49.2 to 49.6 |
| Bali      |  192 |     48.7 to 50.0 |
| Maluku    |   11 |     48.3 to 50.4 |

</div>
<!--slot-->
Reported cases per 100,000 people a year.
{{% /lectures/table %}}

This is [**overdispersion**](/lectures/statistics/counts/): places differ for many reasons besides luck, among
them climate, crowding, age, how cases are found and how they are reported.
Cases of an infection also come in clusters. A funnel plot then needs wider
curves that allow for this extra spread, or it flags almost everybody.

Here are all provinces, for looking up.

{{% lectures/table %}}
<div class="table-scroll">

| Province           | Million people | Rate |
|:-------------------|---------------:|-----:|
| Bali               |            4.4 |  192 |
| East Kalimantan    |            4.5 |  141 |
| North Sulawesi     |            2.5 |   78 |
| Central Kalimantan |            2.5 |   74 |
| Riau Islands       |            2.1 |   74 |
| Bengkulu           |            1.8 |   73 |
| Yogyakarta         |            3.7 |   72 |
| Gorontalo          |            1.2 |   72 |
| Jakarta            |           10.5 |   69 |
| Bangka Belitung    |            1.5 |   69 |
| West Sulawesi      |            1.3 |   64 |
| Southeast Sulawesi |            2.5 |   63 |
| West Nusa Tenggara |            4.8 |   56 |
| West Java          |           48.4 |   54 |
| West Kalimantan    |            4.6 |   53 |
| Central Sulawesi   |            2.9 |   53 |
| Lampung            |            8.2 |   52 |
| South Kalimantan   |            4.1 |   51 |
| East Nusa Tenggara |            5.2 |   49 |
| West Sumatra       |            5.3 |   48 |
| North Sumatra      |           13.9 |   44 |
| South Sulawesi     |            8.7 |   41 |
| North Maluku       |            1.2 |   41 |
| Aceh               |            4.9 |   40 |
| East Java          |           39.3 |   38 |
| Jambi              |            3.6 |   37 |
| South Sumatra      |            7.8 |   37 |
| Riau               |            7.0 |   37 |
| Banten             |           12.6 |   33 |
| West Papua         |            1.0 |   29 |
| Central Java       |           33.2 |   29 |
| Papua              |            3.8 |   16 |
| Maluku             |            1.8 |   11 |

</div>
<!--slot-->
Reported dengue per 100,000 people a year, 2015 to 2024. Population of 2016; North Kalimantan is within East Kalimantan.
{{% /lectures/table %}}
{{% lectures/code %}}

``` r
top_ci <- poisson.test(dec[top], villages$people[top])$conf.int
round(top_ci * 1000)
```

    [1]  9 65
    attr(,"conf.level")
    [1] 0.95

``` r
e <- sum(places$cases) / sum(places$population) *
  places$population
sum(outside(places$cases, e, 0.05))
```

    [1] 32

``` r
sum(outside(places$cases, e, 0.002))
```

    [1] 32

``` r
spread <- sum((places$cases - e)^2 / e) / (nrow(places) - 1)
spread
```

    [1] 11095.87

``` r
low_rate <- qpois(0.025, e) / (places$population * years) * 1e5
high_rate <- qpois(0.975, e) / (places$population * years) * 1e5
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
month <- substr(cases$visit, 1, 7)
dec <- tabulate(cases$village[month == "2024-12"], 96)
rate <- dec / villages$people * 1000
whole <- sum(dec) / sum(villages$people) * 1000
top <- which.max(rate)
sum(dec)
```

    [1] 186

``` r
whole
```

    [1] 6.381008

``` r
c(people = villages$people[top], cases = dec[top],
  rate = rate[top])
```

       people     cases      rate 
    180.00000   5.00000  27.77778 

``` r
sum(dec == 0)
```

    [1] 16

``` r
small <- rank(villages$people, ties.method = "first") <= 48
tally <- sapply(split(cases$village, month),
                tabulate, nbins = 96)
first <- apply(tally / villages$people, 2,
               function(r) mean(small[r == max(r)]))
sum(first)                  # months led by a smaller village
```

    [1] 25

``` r
mean(tally[small, ] == 0)   # empty months, smaller villages
```

    [1] 0.3454861

``` r
mean(tally[!small, ] == 0)  # empty months, larger villages
```

    [1] 0.1903935

``` r
k3 <- tabulate(cases$village, 96)  # all 36 months
e1 <- whole / 1000 * villages$people
e3 <- sum(k3) / sum(villages$people) * villages$people
outside <- function(k, e, p) {
  k > qpois(1 - p / 2, e) | k < qpois(p / 2, e)
}
# how many luck alone would put outside the 95% curves
by_luck <- function(e) {
  sum(ppois(qpois(0.975, e), e, lower.tail = FALSE) +
        ppois(qpois(0.025, e) - 1, e))
}
c(sum(outside(dec, e1, 0.05)), by_luck(e1))
```

    [1] 2.000000 1.405592

``` r
c(sum(outside(k3, e3, 0.05)), by_luck(e3))
```

    [1] 24.000000  4.130153

``` r
c(sum(outside(dec, e1, 0.002)), sum(outside(k3, e3, 0.002)))
```

    [1] 0 7

``` r
rank(-k3 / villages$people, ties.method = "min")[top]
```

    [1] 19

``` r
# smooth Poisson limit for an expected count e
limit <- function(e, p) {
  uniroot(function(k) pgamma(e, k + 1, lower.tail = FALSE) - p,
          c(-1, 3 * e + 40))$root
}
size <- seq(150, 620, 5)
panel <- function(k, months, p0, name) {
  e <- p0 * villages$people * months
  dots <- data.frame(
    n = villages$people, name = name,
    rate = k / villages$people / months * 1000,
    out = ifelse(outside(k, e, 0.05), "outside", "inside"))
  curve <- function(p, up) {
    y <- sapply(p0 * size * months, limit, p = p) + up
    data.frame(n = size, rate = pmax(y, 0) / size / months * 1000,
               name = name, side = paste(p, up))
  }
  level <- data.frame(rate = p0 * 1000, name = name)
  list(dots = dots, mean = level,
       inner = rbind(curve(0.025, 0), curve(0.975, 1)),
       outer = rbind(curve(0.001, 0), curve(0.999, 1)))
}
one <- panel(dec, 1, sum(dec) / sum(villages$people),
             "December 2024")
all <- panel(k3, 36, sum(k3) / sum(villages$people) / 36,
             "All 36 months")
both <- Map(rbind, one, all)
order_of <- c(one$mean$name, all$mean$name)
both <- lapply(both, function(d) {
  d$name <- factor(d$name, order_of)
  d
})
ggplot(both$dots, aes(n, rate)) +
  geom_hline(data = both$mean, aes(yintercept = rate)) +
  geom_line(data = both$inner, aes(group = side),
            linetype = "dashed") +
  geom_line(data = both$outer, aes(group = side),
            colour = "#8b9096") +
  geom_point(aes(colour = out, shape = out), size = 2,
             alpha = 0.8) +
  scale_colour_manual(values = c(inside = "#0f7981",
                                 outside = "#8a4b00"),
                      guide = "none") +
  scale_shape_manual(values = c(inside = 16, outside = 17),
                     guide = "none") +
  facet_wrap(~name, ncol = 2) +
  scale_x_continuous(breaks = c(200, 400, 600)) +
  coord_cartesian(ylim = c(0, 30)) +
  labs(x = "People in the village",
       y = "Cases per 1,000 a month")
```

``` r
away <- villages$distance > 8  # km from the health centre
tapply(k3, away, sum) / tapply(villages$people, away, sum) /
  3 * 1000
```

       FALSE     TRUE 
    66.50366 48.38028 

``` r
low <- k3 < qpois(0.025, e3)
c(low = sum(low), low_and_far = sum(low & away))
```

            low low_and_far 
             14          14 

{{% lectures/then %}}
How the curves are drawn, and why provinces break the funnel
{{% /lectures/then %}}
{{% /lectures/code %}}

## Back to the officer

The note is short:

> Reported dengue in Indonesia is usually highest early in the year, and the
> height of the wave changes greatly from year to year. West Java reports the
> most cases, Bali the most for its size. These reports cannot say who.
>
> In our district, which is simulated, children come with diarrhoea far more
> often than adults, and distant villages record fewer cases. One month is too
> little to rank villages.

The officer reads it twice. "Far villages come less. Does distance go with
illness, or only with coming?"

Describing shows patterns. To measure how strongly one thing goes with another,
we put two groups side by side and compare, in
[Twice the Risk of What?](/lectures/community-epidemiology/association/)

[^1]: Clarke, J., Lim, A., Gupte, P., Pigott, D. M., van Panhuis, W. G., &
    Brady, O. J. (2024). A global dataset of publicly available dengue case
    count data. *Scientific Data*, 11, 296.
    <https://doi.org/10.1038/s41597-024-03120-7>. We use OpenDengue version 1.4,
    <https://doi.org/10.6084/m9.figshare.24259573> (CC BY 4.0), with province
    populations from the World Bank (CC BY 4.0). Provinces split since 2016 are
    added together again.

[^2]: Harapan, H., Michie, A., Mudatsir, M., Sasmono, R. T., & Imrie, A.
    (2019). Epidemiology of dengue hemorrhagic fever in Indonesia: analysis of
    five decades data from the National Disease Surveillance. *BMC Research
    Notes*, 12, 350. <https://doi.org/10.1186/s13104-019-4379-9>. It counts
    severe dengue only, and its authors expect under-reporting.

[^3]: Spiegelhalter, D. J. (2005). Funnel plots for comparing institutional
    performance. *Statistics in Medicine*, 24(8), 1185-1202.
    <https://doi.org/10.1002/sim.1970>
