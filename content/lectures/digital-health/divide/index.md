---
title: Who Is Left Outside?
description: >-
  Gaps in who reads their record online, measured two ways, and an invented
  ladder that shows how small losses multiply. Then what to keep open, whom to
  count and what to change on a page.
date: 2024-03-23T00:00:00.000Z
weight: 120
tags:
  - digital-health
  - health-equity
  - accessibility
  - r
math: true
params:
  kind: lecture
---


On Monday the booking desk at the health centre in district 1 closes, because
booking is online now. By Friday the queue is gone, and the director photographs
the empty bench for the annual report.

The health officer, who wants everybody reached, asks where the
people on the bench have gone. You look after the numbers at a heart clinic in the capital, and the director has
brought you the question. The district is one of ten in an invented province with
120 places of care
([An App for Everything](/lectures/digital-health/landscape/)).

The engineer checks. The system was up all week, and every booking that reached
it went through. A booking that nobody could begin, though, leaves no trace in any machine.

## Thirty-six and fifteen

We have no figures on who books online, so we use the nearest thing that has been
counted, [reading one's own health record online](/lectures/digital-health/portal/).

Eurostat, the statistics office of the European Union, asks people whether they
did that in the last three months.[^1] In 2022, in the Union,
36 in 100 people with a high level of
education (college or university) said yes. Among those with a low level
(lower secondary school at most) it was
15. The survey stops at age 74, so
anybody older is outside before we begin.

We can measure that gap in two ways. Taking one share from the other gives the
**difference**, in percentage points. Dividing one by the other gives the
**ratio**. Here are both, for three places.

{{% lectures/table %}}
<div class="table-scroll">

| 2022           | High, low (%) | Points | Times |
|:---------------|--------------:|-------:|------:|
| Finland        |        85, 68 |     18 |   1.3 |
| European Union |        36, 15 |     21 |   2.4 |
| Romania        |       23, 1.3 |     22 |    17 |

</div>
<!--slot-->
Reading one's record online, by education.
{{% /lectures/table %}}

By difference the three are close together. By ratio Romania stands far apart
from the other two. Now add Denmark, where the difference is
27
points, wider than Romania's, and the ratio only
1.5. Which
country is more unequal depends on which sum you did. <a href="#fig-education" class="quarto-xref">Figure 1</a> shows why.
These are answers to a survey, so small differences between countries mean
little.

<figure id="fig-education">
<img src="figures/fig-education-1.svg" alt="Two panels of four lines, for Finland, Denmark, the European Union and Romania, each from the share with low education to the share with high education, in 2022. In the upper panel, with an ordinary axis, the lines differ little in length and Denmark has the longest. In the lower panel, where the axis multiplies, Romania has by far the longest line, from 1.3 to 23 per cent, and Finland the shortest." loading="lazy">
<figcaption>Figure 1: The same shares drawn twice. Above, the length of a line is the difference. Below, where each step along the axis multiplies, the length is the ratio.</figcaption>
</figure>
{{% lectures/deeper %}}
All the countries at once
<!--slot-->
<figure id="fig-countries">
<img src="figures/fig-countries-1.svg" alt="A scatter of countries by the difference and the ratio between those with high and low education who read their record online. The points do not lie on a rising line. Greece is furthest to the right, Ireland highest, and Germany and Serbia sit at the far left with middling ratios." loading="lazy">
<figcaption>Figure 2: Each point is a country, or the Union, in 2022. Further right is a wider difference, higher up a larger ratio, and the two rankings disagree.</figcaption>
</figure>

31 countries and the Union have both figures. In <a href="#fig-countries" class="quarto-xref">Figure 2</a> Greece has the
widest difference, 49 points, and Ireland the largest
ratio, about 31, because its lower share is under 1 in 100.
A few answers more or less would move such a ratio a long way. Germany and
Serbia sit at the far left because hardly anybody there read a record, educated
or not. A small gap can mean that everybody is in, or that everybody is out.

These are answers to a survey, from samples, with no intervals in this file.
Education and age are tangled too, since many older people left school earlier,
and a share by education does not take age out.

{{% lectures/code %}}

``` r
wide <- merge(
  now[now$group == "high education", c("code", "record")],
  now[now$group == "low education", c("code", "record")],
  by = "code", suffixes = c("_high", "_low"))
wide <- wide[complete.cases(wide), ]
wide$difference <- wide$record_high - wide$record_low
wide$ratio <- wide$record_high / wide$record_low
named <- c("DE", "DK", "EL", "FI", "IE", "RO", "RS")
tag <- wide[wide$code %in% named, ]
tag$name <- c("Germany", "Denmark", "Greece", "Finland",
              "Ireland", "Romania", "Serbia")[match(tag$code, named)]
eu <- wide[wide$code == "EU", ]
# where each name sits beside its point
tag$h <- ifelse(tag$code %in% c("DK", "EL"), 0.5, -0.15)
tag$v <- ifelse(tag$code %in% c("DK", "EL", "RS"), -0.9, 0.4)
tag$v[tag$code == "DE"] <- 1.2
ggplot(wide, aes(difference, ratio)) +
  geom_point(size = 2.5, colour = "#0f7981") +
  geom_text(data = tag, aes(label = name, hjust = h, vjust = v)) +
  annotate("segment", x = eu$difference, y = eu$ratio,
           xend = 25, yend = 5) +
  annotate("text", x = 25.5, y = 5.5, label = "EU") +
  scale_x_continuous(limits = c(0, 55)) +
  scale_y_log10(limits = c(0.9, 45), breaks = c(1, 3, 10, 30)) +
  labs(x = "Difference (points)", y = "Ratio (times)")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/walkthrough id="1" %}}
Is the age gap wider in Finland or in Romania?
<!--slot-->

1.  Note who read their record, aged 25 to 54 and then 65 to 74.

    Finland: 81.4% and 69.4%

    Romania: 10.9% and 3.6%

2.  Subtract, the older from the younger.

    Finland: 81.4 - 69.4 = 12.0

    Romania: 10.9 - 3.6 = 7.3

3.  Now divide, the younger by the older.

    Finland: 81.4 / 69.4 = 1.2

    Romania: 10.9 / 3.6 = 3.0

{{% lectures/result %}}

By difference Finland has the wider gap. By ratio Romania has, where the
younger group is 3 times as likely to read as the older.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{difference} = p_1 - p_2$$

$$\text{ratio} = \frac{p_1}{p_2}$$

\(p_1\) and \(p_2\) are the shares in the two groups.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
age <- function(code)
  round(c(younger = share(code, "25 to 54"),
          older = share(code, "65 to 74")), 1)
age("FI")
```

    younger   older 
       81.4    69.4 

``` r
age("RO")
```

    younger   older 
       10.9     3.6 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Both sums are right. The difference says how many more in every 100 one group
loses. The ratio says how lopsided the chances are. Neither says how many
are outside altogether: 31 in 100 of the older Finns did not
read their record, against 96 of the older Romanians.

Anybody who reports a gap should give the difference, the ratio and the two
shares they came from, since one of them alone can be chosen to suit the speaker.

{{% lectures/deeper %}}
Count those who do not read, and the ratio turns round
<!--slot-->

Ask instead who did **not** read. With low education that is
32 in 100 in Finland and 99 in
Romania. With high education it is 15 and
77. The ratios are now
2.2 for Finland and
1.3 for Romania, so Finland looks the
more unequal. The differences are the same as before,
18 and 22 points. A ratio depends
on whether you count the success or the failure, so say which you counted.

Other measures use every group at once instead of two, among them the slope
index and the concentration index. They are taught in
[The Average Village](/lectures/community-epidemiology/inequality/).

{{% lectures/code %}}

``` r
not_read <- 100 - edu[, c("low", "high")]
data.frame(place = edu$place,
           ratio_readers = round(edu$high / edu$low, 1),
           ratio_others = round(not_read$low / not_read$high, 1))
```

               place ratio_readers ratio_others
    1        Finland           1.3          2.2
    2 European Union           2.4          1.3
    3        Romania          17.3          1.3

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
online <- read.csv("../files/online.csv")
now <- online[online$year == 2022, ]
share <- function(code, group)
  now$record[now$code == code & now$group == group]
share("EU", "high education")
```

    [1] 35.94

``` r
share("EU", "low education")
```

    [1] 14.69

``` r
places <- c(FI = "Finland", EU = "European Union", RO = "Romania")
edu <- data.frame(
  place = unname(places),
  high = sapply(names(places), share, group = "high education"),
  low = sapply(names(places), share, group = "low education"))
edu$difference <- edu$high - edu$low
edu$ratio <- edu$high / edu$low
print(edu, row.names = FALSE, digits = 3)
```

              place high   low difference ratio
            Finland 85.3 67.71       17.6  1.26
     European Union 35.9 14.69       21.2  2.45
            Romania 23.2  1.34       21.9 17.32

``` r
library(ggplot2)
four <- c(FI = "Finland", DK = "Denmark", EU = "EU", RO = "Romania")
ends <- data.frame(place = factor(four, rev(four)),
  low = sapply(names(four), share, group = "low education"),
  high = sapply(names(four), share, group = "high education"))
dumbbell <- ggplot(ends, aes(y = place)) +
  geom_segment(aes(x = low, xend = high, yend = place),
               linewidth = 1.2, colour = "grey60") +
  geom_point(aes(x = low), colour = "#8a4b00", size = 4,
             shape = 15) +
  geom_point(aes(x = high), colour = "#0f7981", size = 4) +
  labs(x = NULL, y = NULL)
adds <- dumbbell + scale_x_continuous(limits = c(0, 100)) +
  labs(title = "Square: low. Circle: high (%)")
times <- dumbbell +
  scale_x_log10(limits = c(1, 100), breaks = c(1, 3, 10, 30, 100)) +
  labs(title = "Each step multiplies (%)")
grid::grid.newpage()
print(adds, vp = grid::viewport(y = 0.75, height = 0.5))
print(times, vp = grid::viewport(y = 0.25, height = 0.5))
```

{{% lectures/then %}}
All the countries at once
{{% /lectures/then %}}
{{% lectures/then %}}
Is the age gap wider in Finland or in Romania?
{{% /lectures/then %}}
{{% lectures/then %}}
Count those who do not read, and the ratio turns round
{{% /lectures/then %}}
{{% /lectures/code %}}

## A ladder to the booking page

Measuring the gap does not tell us what stopped anybody. Think of the booking page as the top of a ladder. A person needs a line, then a
device that opens the page, then the skill to find the right button and the trust
to type a name into it. The words must be in a language the person reads. And the
page must fit, so that someone who sees poorly or whose hand shakes can use it.

In 2022, 93 in 100 people in Finland used the internet, and
86 in Romania.[^2] For reading a record, among those aged 16 to
74, the figures were 79 and
8. Skill, trust and whether there was a record to
read may all lie in between; these figures cannot tell them apart.

**eHealth literacy** is the ability to find,
understand and judge health information from electronic sources, and to use it
on a health problem. A telephone survey in Israel in 2008 asked people who used
the internet for health. Those who rated their own eHealth literacy high were
younger and a little better educated than those who rated it low. People with a chronic illness rated theirs
a little lower than others did.[^3] Nobody was watched at a screen; these are
opinions of one's own skill.

Back to district 1, whose adults we take from
[community epidemiology](/lectures/community-epidemiology/population/), where a
program made them up. Line the households up
from poorest to richest, cut the line into five equal parts, and take the adults
of the two ends, the poorest and the richest **fifth**.

The file knows nothing about phones, so we have to invent a share for each rung.
It says how many of those who have got this far get past the next one.

{{% lectures/table %}}
<div class="table-scroll">

| Rung             | Poorest fifth | Richest fifth |
|:-----------------|--------------:|--------------:|
| A line           |           80% |           98% |
| A device         |           75% |           97% |
| Skills           |           65% |           90% |
| Trust            |           80% |           90% |
| A language       |           85% |           98% |
| A page that fits |           90% |           97% |

</div>
<!--slot-->
Invented shares of those reaching a rung who get past it.
{{% /lectures/table %}}

Even at the worst rung, skills, about two in three of the poorer adults who
reach it get past.

{{% lectures/walkthrough id="2" %}}
How many of each fifth reach the top?
<!--slot-->

1.  Start with 100 adults of the poorest fifth. The line and the device leave

    100 × 0.8 × 0.75 = 60

2.  Take the next two rungs, skills and trust.

    60 × 0.65 × 0.8 = 31

3.  Then the language and the page.

    31 × 0.85 × 0.9 = 24

4.  Do the same for 100 adults of the richest fifth.

    100 × 0.98 × 0.97 × 0.9 × 0.9 × 0.98 × 0.97 = 73

{{% lectures/result %}}

73 of the richer hundred arrive and 24 of the poorer. That is a
difference of 49 points and a ratio of
3.1.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{share at the top} = s_1 \times s_2 \times \dots \times s_6$$

\(s_1\) is the share that passes the first rung. Each later \(s\) is the share
of those still on the ladder, which is what allows the multiplying.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

The whole fall is in <a href="#fig-ladder" class="quarto-xref">Figure 3</a>.

<figure id="fig-ladder">
<img src="figures/fig-ladder-1.svg" alt="Two falling lines over seven stages, from all adults to past a page that fits. The line for the richest fifth falls gently to 73 in 100. The line for the poorest fifth falls steeply to 24 in 100." loading="lazy">
<figcaption>Figure 3: Small losses at each rung multiply. Simulated district, invented shares.</figcaption>
</figure>
{{% lectures/keynumber %}}
24 in 100
<!--slot-->

adults of the poorest fifth reach the top of our invented ladder, though no
single rung stops more than 35 in 100 of those who
reach it.

{{% /lectures/keynumber %}}

The engineer would mend the worst rung. Give the poorer adults the
richer adults' skills, and 24 becomes
33. That is worth doing, and it
still leaves them far from 73.

{{% lectures/deeper %}}
Which rung would pay most?
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| Mend only this rung | Poorest reaching the top |
|:--------------------|-------------------------:|
| A line              |                       29 |
| A device            |                       31 |
| Skills              |                       33 |
| Trust               |                       27 |
| A language          |                       28 |
| A page that fits    |                       26 |

</div>
<!--slot-->
Of every 100, invented as before.
{{% /lectures/table %}}

In a product, raising one rung by a quarter raises the top by a quarter,
wherever the rung stands. The lowest shares have the most room. A real plan also
needs what each repair costs.

Real rungs are less tidy than ours. They move together: a person with a new
phone may learn faster. That is why each share must be measured among those who
passed the rung before, not for each rung alone.

{{% lectures/code %}}

``` r
mended <- top[["poorest"]] * rungs$richest / rungs$poorest
data.frame(rung = rungs$rung, at_top = round(100 * mended))
```

                  rung at_top
    1           A line     29
    2         A device     31
    3           Skills     33
    4            Trust     27
    5       A language     28
    6 A page that fits     26

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
connect <- read.csv("../files/connect.csv")
connect[connect$year == 2022 & connect$code %in% c("FIN", "ROU"),
        c("country", "internet")]
```

         country internet
    456  Finland     93.0
    1168 Romania     85.5

``` r
# SIMULATED adults; the shares on the ladder are INVENTED
district <- read.csv("../../data/district.csv")
adults <- c(poorest = sum(district$wealth == 1),
            richest = sum(district$wealth == 5))
rungs <- data.frame(
  rung = c("A line", "A device", "Skills", "Trust",
           "A language", "A page that fits"),
  poorest = c(0.80, 0.75, 0.65, 0.80, 0.85, 0.90),
  richest = c(0.98, 0.97, 0.90, 0.90, 0.98, 0.97))
top <- c(poorest = prod(rungs$poorest),
         richest = prod(rungs$richest))
adults
```

    poorest richest 
       4117    4056 

``` r
round(top, 3)
```

    poorest richest 
      0.239   0.732 

``` r
stage <- c("All adults", rungs$rung)
left <- data.frame(
  stage = factor(rep(stage, 2), rev(stage)),
  fifth = rep(c("Poorest fifth", "Richest fifth"), each = 7),
  still = 100 * c(cumprod(c(1, rungs$poorest)),
                  cumprod(c(1, rungs$richest))))
ggplot(left, aes(still, stage, group = fifth, colour = fifth,
                 shape = fifth, linetype = fifth)) +
  geom_path(linewidth = 1) +
  geom_point(size = 3.5) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_shape_manual(values = c(15, 16)) +
  scale_linetype_manual(values = c("solid", "42")) +
  scale_x_continuous(limits = c(0, 100)) +
  labs(x = "Still on the ladder, of every 100", y = NULL,
       colour = NULL, shape = NULL, linetype = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
Which rung would pay most?
{{% /lectures/then %}}
{{% /lectures/code %}}

## A better page can widen the gap

Suppose the director buys a handsome app. On our ladder it helps the richer
adults' skills and trust a good deal, and the poorer adults' skills a little,
again by numbers we made up.

The share at the top goes from 24 to 25 in the
poorest fifth and from 73 to 83 in the richest. Use
is up, and the report says so truthfully. The difference has grown from
49 points to
58.

The name for this is **intervention-generated inequality**, meaning something that helps, and helps the better off more. Veinot and colleagues argue that health
informatics is especially prone to it, and name four places where it starts. They are
who can get the thing, who takes it up, who stays with it, and for whom it
works.[^4]

Their precautions are practical. Offer access in libraries and community
groups. Keep a version for text messages or a slow line. Offer everybody an
account instead of waiting to be asked. Use plain words. Pay for training and help, and test with people likely to
struggle. Ask of every improvement whom it helps most.

{{% lectures/takeaway %}}

In our invented district 24 of 100 adults of the poorest fifth reach
the top of the ladder and 73 of the richest, and the new app widens
that gap from 49 points to
58.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
# INVENTED: what a new app might change
app <- rungs
app$richest[3:4] <- c(0.97, 0.95)
app$poorest[3] <- 0.68
new_top <- c(poorest = prod(app$poorest),
             richest = prod(app$richest))
round(100 * rbind(before = top, after = new_top))
```

           poorest richest
    before      24      73
    after       25      83

{{% /lectures/code %}}

## Keep another door open

The records officer would reopen the booking desk. Neither that desk nor a
telephone line has to work as before, but it has to be a real way in. That means the same
appointments as online, without an extra fee or a sigh from whoever answers. It
also has to stay open in the second year, when somebody proposes a saving.

Many people get through with help. A grandchild who books for them also sees
what is on the screen. A **paid helper** at the desk or in the library is there
on the day and works under the clinic's
[rules on who may see what](/lectures/interoperability/access/). The person
decides what the helper may open. Put the hours in the budget.

## Count those who did not come

The system's records hold only those who got to the top. Take our two fifths,
and suppose booking went exactly as the invented ladder says.

The two fifths have about as many adults each. Yet of those among them who book,
only 25 in 100 come from the poorest, while
74 in 100 of those left out do. A satisfaction survey inside
the app would question the first crowd and report that people are pleased.

To see the second crowd you need a list that the app did not make, such as last
year's patients. Count, by village and age, who came then and has not come since.
Telephone or visit some of them and ask where they stopped. Count the bookings
begun and never finished. Keep only what the counting needs, and say beforehand
what result would reopen the desk.

Crawford and Serhal write that without data on health equity, its outcomes cannot
be watched. They also ask that people from groups at a disadvantage help
to design these services.[^5]

{{% lectures/code %}}

``` r
through <- adults * top
stopped <- adults - through
round(rbind(adults, through, stopped))
```

            poorest richest
    adults     4117    4056
    through     983    2969
    stopped    3134    1087

{{% /lectures/code %}}

## Five things to change on a page

The last rung belongs to whoever builds the page. The yardstick is the
Web Content Accessibility Guidelines, **WCAG**. Version 2.2 sorts its tests into
three levels, and we would write the middle one, AA, into the contract.[^6]

First, text needs a **contrast ratio** of at least 4.5 to 1
against its background, a measure that runs from 1 (invisible) to 21 (black on
white). Large text, at least 18 point, or 14 point bold, may have 3 to 1. Logos
and greyed-out buttons are excused. <a href="#fig-contrast" class="quarto-xref">Figure 4</a> tries a designer's pale
grey.

<figure id="fig-contrast">
<img src="figures/fig-contrast-1.svg" alt="Three lines reading Your visit is on Tuesday, in light, middle and dark grey. Their contrast ratios against white are 2.4 to 1, which fails, then 4.5 to 1 and 8.5 to 1, which pass." loading="lazy">
<figcaption>Figure 4: The same sentence in three greys on white. Only the lower two pass for ordinary text.</figcaption>
</figure>

Second, text must be able to grow to 200 per cent, with no
special software, without losing anything on the page or anything it does;
captions and pictures of text are excepted. WCAG sets no smallest letter size.

Third, a target for a finger or a mouse should be at least
24 by 24 CSS pixels, the unit in which web pages are measured. Smaller ones can
pass if there is enough room around them, and there are a few other exceptions.

Fourth, signing in must not require remembering a
password or solving a puzzle, unless there is another way or some help, such as
being allowed to paste. Recognising objects, or pictures you once uploaded, is
let through at this level.

Fifth, what a person has typed already in the same process is filled in
or offered for choosing. There are exceptions, for security among others. This
one is in the lowest level, A.

A page can pass all five and still be useless, since WCAG only asks it to tell
software which language it is in. Watch five people try it, with their
own glasses and phones.

{{% lectures/deeper %}}
Where the contrast ratio comes from
<!--slot-->

Each colour on a screen is a mix of red, green and blue. From the mix comes the
**relative luminance**, its brightness from 0 for black to 1 for white, with
green counting most and blue least. The ratio is

$$\frac{L_1 + 0.05}{L_2 + 0.05}$$

where \(L_1\) is the lighter colour and \(L_2\) the darker. For white on black it
is 1.05 / 0.05 = 21. The code behind <a href="#fig-contrast" class="quarto-xref">Figure 4</a> follows the definition in the
guidelines, so it can check any pair of colours.

The stricter level, AAA, asks 7 to 1 for ordinary text and targets of 44 by 44
pixels. It is a good aim where many patients are old.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
luminance <- function(colour) {
  v <- col2rgb(colour)[, 1] / 255
  v <- ifelse(v <= 0.04045, v / 12.92, ((v + 0.055) / 1.055)^2.4)
  sum(c(0.2126, 0.7152, 0.0722) * v)
}
contrast <- function(colour)
  (luminance("white") + 0.05) / (luminance(colour) + 0.05)
grey <- c("#a6a6a6", "#767676", "#4d4d4d")
ratios <- sprintf("%.1f", sapply(grey, contrast))
lines <- data.frame(y = 3:1, grey,
  verdict = paste0(ratios, " to 1: ",
                   c("fails", "passes", "passes")))
ggplot(lines, aes(y = y)) +
  geom_text(aes(x = 0, colour = grey,
                label = "Your visit is on Tuesday."),
            hjust = 0, size = 6) +
  geom_text(aes(x = 0, label = verdict), hjust = 0,
            position = position_nudge(y = -0.4)) +
  scale_colour_identity() +
  scale_x_continuous(limits = c(0, 1)) +
  scale_y_continuous(limits = c(0.4, 3.3)) +
  theme(axis.text = element_blank(), axis.title = element_blank(),
        axis.ticks = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        plot.background = element_rect(fill = "white", colour = NA))
```

{{% /lectures/code %}}

## The booking desk opens again

The director asks who was outside. In our invented district it is mostly poorer
adults, who stopped at one rung or another and are missing from the system's own
counts. Nothing is wrong with them. The booking page asked six things of them, and
the booking desk had asked only that they
come.

On the next Monday the booking desk in district 1 opens
again, with the same appointments
as the page. The health officer has last year's list of patients and a pencil,
and begins to count, village by village, those who came then and have not come
since.

[^1]: Eurostat. Individuals, internet activities (isoc_ci_ac_i),
    indicator "accessing personal health records online", 2022. CC BY 4.0.
    <https://ec.europa.eu/eurostat/databrowser/view/isoc_ci_ac_i/>

[^2]: World Bank. World Development Indicators, individuals using the
    internet (% of population). CC BY 4.0.
    <https://data.worldbank.org/indicator/IT.NET.USER.ZS>

[^3]: Neter E, Brainin E (2012). eHealth literacy: extending the digital
    divide to the realm of health information. *Journal of Medical Internet
    Research*. <https://doi.org/10.2196/jmir.1619>

[^4]: Veinot TC, Mitchell H, Ancker JS (2018). Good intentions are not
    enough: how informatics interventions can worsen inequality. *Journal of the
    American Medical Informatics Association*.
    <https://doi.org/10.1093/jamia/ocy052>

[^5]: Crawford A, Serhal E (2020). Digital health equity and COVID-19:
    the innovation curve cannot reinforce the social gradient of health.
    *Journal of Medical Internet Research*. <https://doi.org/10.2196/19361>

[^6]: World Wide Web Consortium (2023). Web Content Accessibility Guidelines
    (WCAG) 2.2, W3C Recommendation, 5 October 2023, success criteria 1.4.3,
    1.4.4, 2.5.8, 3.1.1, 3.3.7 and 3.3.8. <https://www.w3.org/TR/WCAG22/>
