---
title: Who Gave It to Whom?
description: >-
  Measles in one German village in 1861, with every child written down.
  Following the chain from child to child shows how fast it moves and when it
  runs out of people.
date: 2025-03-22T00:00:00.000Z
weight: 120
tags:
  - epidemiology
  - infectious-disease
  - r
math: true
aliases:
  - /lectures/comm-epid/transmission/
  - /lectures/comm-epid/transmission/slide/
params:
  kind: lecture
---


You are on loan from the heart clinic to the district health office, where [a
supper that made its guests ill](/lectures/community-epidemiology/outbreak/) has just been
traced to what they ate.

"Now take measles," says the health officer. "One child has it. Then thirty. No
dish does that. Who gave it to whom, and will it stop?"

To learn how to answer, we borrow an unusually full record. At the end of 1861
measles went through Hagelloch, a village in Germany. Albert Pfeilsticker wrote
the sick children down one by one, with their house, their school class and the
day each first felt ill.[^1] These are real children of another time and
place, not the people of our district.

There were 188 of them, and 12 died,
9 of them too young for school. Each
row of the record was somebody's child. We will count with care.

{{% lectures/code %}}

``` r
measles <- read.csv("../../data/measles.csv")
# the day of the first symptoms, and the day the rash came out
measles$ill <- as.Date(measles$prodrome, format = "%Y-%m-%d")
measles$rashed <- as.Date(measles$rash, format = "%Y-%m-%d")
nrow(measles)
```

    [1] 188

``` r
table(died = measles$death != "", school = measles$class)
```

           school
    died    first preschool second
      FALSE    30        81     65
      TRUE      0         9      3

{{% /lectures/code %}}

## A line from each child to the next

The guests at the supper fell ill within a day of each other. These children did
not: setting one late case aside, the first felt ill on
30 October and the last on
15 December. One sick child
made another sick. So we want something like a family tree: a dot for each
child, and a line from the child who passed it on.

Nobody saw measles pass. The sources in this record were worked out long
afterwards, by Heike Oesterle in 1992.[^2] Read every line as "probably".
184 children have a likely source, and
4 have none.

<figure id="fig-tree">
<img src="figures/fig-tree-1.svg" alt="A tree of 187 dots spread from left to right by the date of first symptoms, from 30 October to 15 December 1861. A few early children branch into many. One boy, ill on 11 November, has 30 lines to children who fell ill about ten days later, drawn in brown. On the right most branches end, with no further lines." loading="lazy">
<figcaption>Figure 1: Who probably gave measles to whom. Each dot is a child, and a line joins it to its likely source; one child, ill in January, is left out.</figcaption>
</figure>

Read <a href="#fig-tree" class="quarto-xref">Figure 1</a> from left to right: that way time runs. Such a picture is a
**transmission tree**, and one path through it is a **chain**. The brown triangle
is a boy we will come back to. First, how fast does a chain move? Follow one and
count the days.

{{% lectures/walkthrough id="1" %}}
How long from one sick child to the next?
<!--slot-->

1.  One of the longest chains has 6 children. They first felt
    ill on these days.

    30 October, 7 November, 15 November, 24 November, 3 December, 12 December

2.  Count the days from each child to the next.

    8, 8, 9, 9, 9

3.  Share the total equally among the 5 steps.

    43 / 5 = 8.6 days

{{% lectures/result %}}

In this chain a new child fell ill about every 9 days.

{{% /lectures/result %}}
{{% lectures/formula %}}

The serial interval of one link is the onset of the child minus the onset of
its source:

$$s = t_{\text{child}} - t_{\text{source}}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
# how many steps each child is from a child with no known source
measles$step <- ifelse(is.na(measles$infector), 0, NA)
while (anyNA(measles$step)) {
  measles$step <- ifelse(is.na(measles$step),
    measles$step[measles$infector] + 1, measles$step)
}
# follow one of the longest chains back to its start
chain <- which.max(measles$step)
while (!is.na(measles$infector[chain[1]])) {
  chain <- c(measles$infector[chain[1]], chain)
}
measles$ill[chain]
```

    [1] "1861-10-30" "1861-11-07" "1861-11-15" "1861-11-24" "1861-12-03"
    [6] "1861-12-12"

``` r
diff(measles$ill[chain])
```

    Time differences in days
    [1] 8 8 9 9 9

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

One chain may be quicker or slower than the rest, so we measure every line.

{{% lectures/keynumber %}}
10.4
<!--slot-->

days, on average, from the first symptoms of one child to the first symptoms of
a child it infected, over all 184 lines.

{{% /lectures/keynumber %}}

This time from one case to the next is the **serial interval**, the clock of an
epidemic. Of every 100 gaps, 64 were 9 to 11
days, and all lay between 7 and 16. Take it as a good
guide and no measurement: a likely source is partly chosen because the dates
fit.

How many did each child make ill?

{{% lectures/code %}}

``` r
# who each child infected
kids <- split(measles$case, measles$infector)
# one row a child: each child, then those it infected
row <- numeric(nrow(measles))
last <- 0
place <- function(i) {
  last <<- last + 1
  row[i] <<- last
  k <- kids[[as.character(i)]]
  for (j in k[order(measles$ill[k])]) place(j)
}
late <- measles$ill > as.Date("1862-01-01") # one child, January
first <- which(is.na(measles$infector) & !late)
for (i in first[order(measles$ill[first])]) place(i)
measles$row <- row
```

``` r
library(ggplot2)
tree <- subset(measles, !late)
big <- which.max(tabulate(measles$infector))
links <- subset(tree, !is.na(infector))
links$x0 <- measles$ill[links$infector]
links$y0 <- measles$row[links$infector]
links$big <- links$infector == big
ggplot(links) +
  geom_segment(aes(x = x0, xend = x0, y = y0, yend = row,
                   colour = big), linewidth = 0.3) +
  geom_segment(aes(x = x0, xend = ill, y = row, yend = row,
                   colour = big), linewidth = 0.3) +
  geom_point(data = tree, aes(ill, row), size = 1.1) +
  geom_point(data = tree[big, ], aes(ill, row),
             colour = "#8a4b00", size = 3.5, shape = 17) +
  annotate("text", x = measles$ill[big] - 1, y = measles$row[big],
           label = "one boy", hjust = 1, colour = "#8a4b00") +
  scale_colour_manual(values = c("grey60", "#8a4b00"),
                      guide = "none") +
  scale_x_date(date_breaks = "2 weeks", date_labels = "%e %b") +
  scale_y_reverse() +
  labs(x = "First symptoms, 1861", y = NULL) +
  theme(axis.text.y = element_blank(),
        panel.grid.major.y = element_blank())
```

{{% lectures/then %}}
How long from one sick child to the next?
{{% /lectures/then %}}

``` r
has <- !is.na(measles$infector)
source_ill <- measles$ill[measles$infector[has]]
gap <- as.numeric(measles$ill[has] - source_ill)
mean(gap)
```

    [1] 10.3913

``` r
quantile(gap)
```

      0%  25%  50%  75% 100% 
       7    9   10   11   16 

{{% /lectures/code %}}

## The average that says nothing

The obvious summary is one number: count the lines and share them among the
children.

{{% lectures/walkthrough id="2" %}}
How many others did each child infect, on average?
<!--slot-->

1.  Every line is one child infected by another.

    184 lines

2.  Share them among all the children, also those who infected nobody.

    184 / 188 =
    0.98

{{% lectures/result %}}

Fewer than one each, for measles, one of the most catching diseases there is.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
measles$infected <- tabulate(measles$infector,
                             nbins = nrow(measles))
sum(measles$infected)
```

    [1] 184

``` r
mean(measles$infected)
```

    [1] 0.9787234

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The sum is right and it tells us nothing. A child is infected only once, so
when an epidemic is over there are about as many lines as children, and the
average is close to one for any disease at all. It mixes the early children, who
had a village to infect, with the late ones, who had hardly anybody left.

So ask about a few children at a time. Start with those who have no known source.
The children they infected are the first **generation**, the children those
infected are the second, and so on down the tree.

{{% lectures/table %}}
<div class="table-scroll">

| Generation      | Children | They infected | Each |
|:----------------|---------:|--------------:|-----:|
| No known source |        4 |             8 |  2.0 |
| First           |        8 |            50 |  6.2 |
| Second          |       50 |           102 |  2.0 |
| Third           |      102 |            22 |  0.2 |
| Fourth          |       22 |             2 |  0.1 |
| Fifth           |        2 |             0 |  0.0 |

</div>
<!--slot-->
The chain swells and then dies. Each: the average number of others a child infected.
{{% /lectures/table %}}

The 8 children of the first generation infected
50, about 6 each. That is the growth
people fear, though 30 of those 50 are
given to one child. The 102 children of the third generation
managed only 22 between them.

The average number of others that one case infects is the **reproduction
number**. Above one, the cases that follow outnumber the cases before them. Below
one, there are fewer, and the chain dies out. Counted as things really are, with
some people around already immune or already ill, it is called the **effective
reproduction number**.

{{% lectures/takeaway %}}

An epidemic grows while each case passes it, on average, to more than one other,
and fades when it passes it to fewer.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
by_step <- aggregate(infected ~ step, data = measles,
  FUN = function(x) {
    c(n = length(x), made = sum(x), each = mean(x))
  })
by_step <- data.frame(step = by_step$step, by_step$infected)
by_step
```

      step   n made       each
    1    0   4    8 2.00000000
    2    1   8   50 6.25000000
    3    2  50  102 2.04000000
    4    3 102   22 0.21568627
    5    4  22    2 0.09090909
    6    5   2    0 0.00000000

{{% /lectures/code %}}

## Most children infected nobody

"6 each" sounds as if every child passed measles to a
handful. Count who did what.

<figure id="fig-spread">
<img src="figures/fig-spread-1.svg" alt="Horizontal bars, one for each number of others infected. The bar for nobody is by far the longest, 126 children. The bars shrink quickly: 21 children infected one, 16 two, 12 three, 6 four, and a few six to eight. After a break in the scale stands a single child who infected 30." loading="lazy">
<figcaption>Figure 2: Of 188 children, 126 infected nobody, and one is given 30 others.</figcaption>
</figure>

<a href="#fig-spread" class="quarto-xref">Figure 2</a> is very lopsided: 126 children infected
nobody. At the other end stands the boy of the brown lines, aged
7. He felt ill on 11 November. The
30 children traced to him fell ill
9 to
14 days later, and
26 of them were among his
29 classmates. None of this is a child's
fault: he was ill among children who could catch it.

In many infections a few cases cause a large part of the spread, which is called
**superspreading**.[^3] Here, read it with two cautions.

- Many children fell ill when there was hardly anybody left to infect:
  112 of the
  126 who infected nobody felt ill on 27 November or
  later.
- Thirty may come from how the tree was rebuilt. A classmate who was ill at the
  right time is the natural choice of source, and nobody can check it. A later
  analysis could not tell how many children even the busiest child in its own
  tree had infected.

So do not build a story on one child. Does the whole epidemic tell a steadier
one?

{{% lectures/code %}}

``` r
spread <- data.frame(made = c(0:8, "...", 30))
spread$children <- sapply(spread$made,
  function(k) sum(measles$infected == k))
spread$made <- factor(spread$made, levels = rev(spread$made))
spread$label <- ifelse(spread$made == "...", "", spread$children)
ggplot(spread, aes(children, made)) +
  geom_col(width = 0.75, orientation = "y") +
  geom_text(aes(label = label), hjust = -0.3) +
  scale_x_continuous(limits = c(0, 145)) +
  labs(x = "Children", y = "Others each one infected") +
  theme(panel.grid.major.y = element_blank())
```

``` r
big <- which.max(measles$infected)
measles[big, c("age", "class", "ill", "infected")]
```

       age class        ill infected
    45   7 first 1861-11-11       30

``` r
his <- measles[measles$infector %in% big, ]
table(his$class)
```

        first preschool    second 
           26         1         3 

``` r
sum(measles$class == "first")
```

    [1] 30

{{% /lectures/code %}}

## It runs out of children

A fire dies where the grass is already burnt. A child who has had measles does
not catch it again, so each new case meets fewer who can.

Group the children by the week they felt ill, and take the average in each week.

<figure id="fig-decline">
<img src="figures/fig-decline-1.svg" alt="Two panels over the same dates. The upper one shows children falling ill each day: a few in early November, then many from 21 November to 5 December. The lower one shows, week by week, how many others each of them infected on average: 3.5, 6.2, 4.3, 2.0, 0.2, 0.1 and 0.0. It drops below the dashed line at one in the week from 27 November." loading="lazy">
<figcaption>Figure 3: As more children fell ill, each new one passed measles to fewer. The dashed line marks one other child.</figcaption>
</figure>

In <a href="#fig-decline" class="quarto-xref">Figure 3</a> a child who felt ill in the week from
13 November infected 4.3 others on average. In
the week from 20 November it was 2.0, and from
27 November only 0.2. The first weeks
rest on a handful of children, so do not read much into their exact heights. The
fall is plain.

On 27 November, 123 children had not yet felt ill. Yet the chain was
already failing, because 74 of them felt ill within that week: they had
very likely caught it before. The later analysis counts these
188 as the village's children who could catch measles, and all of
them did.

In an epidemic still running, beware: the newest cases have not yet had time to
infect anybody, so the latest number looks too low. Ours was over long ago.

{{% lectures/deeper %}}
The formal version, and how to report it
<!--slot-->

The average we plotted is the **case reproduction number**: for all cases with
onset in a period, the mean number of others they went on to infect. A second
kind, the *instantaneous* reproduction number, asks how many an infectious
person would infect if conditions stayed as they are on one day.

If \(n_t\) cases have their onset in period <span class="lc-nowrap">\(t\),</span> and case \(i\) infected
\(y_i\) others, then

$$R_t = \frac{1}{n_t} \sum_{i=1}^{n_t} y_i$$

Usually nobody knows who infected whom. Wallinga and Teunis then give every
earlier case a probability of being the source, from the gap between their
onsets and the known spread of serial intervals, and add up those
probabilities.[^4] It needs that spread from somewhere, assumes in its
simple form that no case is missed, and it too gives too low a number for the
newest cases until it is corrected.

The serial interval is measured between symptoms. The **generation interval**
runs from one infection to the next, which is seldom seen. The two need not be
alike, and somebody can even fall ill before the person who infected
them.[^5]

A sentence for a report: "Among 184 reconstructed transmission
pairs the serial interval had a mean of 10.4 days (standard
deviation 1.7, range 7 to 16). The case
reproduction number fell from 6.2 in the week from
6 November to 0.2 in the week from
27 November." Say who decided the pairs, and how. We give no
confidence interval: these are all the cases, and the larger doubt is who
infected whom, which an interval from sampling would not show.

A superspreading event has no fixed size. Lloyd-Smith and colleagues suggest
taking the spread expected by chance alone around the effective number (a
Poisson distribution with that mean), and calling a case a superspreader if it
infects more others than all but 1 in 100 such cases would.

{{% lectures/code %}}

``` r
c(n = length(gap), mean = mean(gap), sd = sd(gap))
```

             n       mean         sd 
    184.000000  10.391304   1.678905 

``` r
median(gap)
```

    [1] 10

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The tree is only as good as its lines. How far could they be wrong?

{{% lectures/deeper %}}
Another method, another tree
<!--slot-->

Groendyke, Welch and Hunter fitted a model of the village to the same dates,
with a network of who was in contact with whom, and let it propose many possible
trees.

- Their number for the start of the epidemic had 95% plausible values (a
  credible interval) from 11.9 to 18.9 with their preferred network, which knows
  about households and school classes. A network that treats every pair alike
  gave 6.2 to 9.8. So it hangs on the assumptions.
- The child who had most in one of their trees, 16 others, was given anything
  from 4 to 34 across all of them. Oesterle's reconstruction gave that child
  none.
- They set aside the child who fell ill in January, long after the rest, as
  probably infected elsewhere.
- In simulations, taking away the contacts of the school classes slowed the
  epidemic but hardly changed how many fell ill in the end. The authors call
  this simplistic: children shut out of school would probably meet more
  elsewhere.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
wave <- subset(measles, ill < as.Date("1862-01-01"))
start <- min(wave$ill)
wave$week <- start + 7 * (as.numeric(wave$ill - start) %/% 7)
weekly <- aggregate(infected ~ week, data = wave,
  FUN = function(x) c(n = length(x), each = mean(x)))
weekly <- data.frame(week = weekly$week, weekly$infected)
weekly
```

            week  n       each
    1 1861-10-30  2 3.50000000
    2 1861-11-06  6 6.16666667
    3 1861-11-13  6 4.33333333
    4 1861-11-20 50 1.98000000
    5 1861-11-27 74 0.17567568
    6 1861-12-04 38 0.05263158
    7 1861-12-11 11 0.00000000

``` r
panels <- c("Children falling ill each day",
            "Others each one infected, by week")
daily <- aggregate(case ~ ill, data = wave, FUN = length)
daily$panel <- factor(panels[1], levels = panels)
weekly$mid <- weekly$week + 3
weekly$panel <- factor(panels[2], levels = panels)
one <- data.frame(panel = weekly$panel[1], y = 1)
ggplot() +
  geom_col(data = daily, aes(ill, case), width = 0.8) +
  geom_hline(data = one, aes(yintercept = y),
             linetype = "dashed") +
  geom_line(data = weekly, aes(mid, each), colour = "#8a4b00") +
  geom_point(data = weekly, aes(mid, each), colour = "#8a4b00",
             size = 2.5) +
  geom_text(data = weekly,
            aes(mid, pmax(each, 1),
                label = sprintf("%.1f", each)),
            vjust = -0.7,
            hjust = c(1, rep(0.2, nrow(weekly) - 1))) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_x_date(date_breaks = "2 weeks", date_labels = "%e %b") +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.18))) +
  labs(x = "First symptoms, 1861", y = NULL)
```

{{% lectures/then %}}
The formal version, and how to report it
{{% /lectures/then %}}
{{% /lectures/code %}}

## How many must be immune

Hagelloch's epidemic ended when the children who could catch it were nearly all
used up. Is there a kinder way?

Picture a child with measles who would pass it to 12 others if all of them could
catch it. Now suppose 11 of those 12 are already immune. Only one falls ill. One
case is followed by one case, and the chain no longer grows.

The number you would get where nobody at all is immune is the **basic
reproduction number**. Our village does not give it: its adults were immune, and
the number depends on how people live and meet. For measles it is often quoted as 12 to 18, and a review of the studies
found that estimates vary more than that.[^6]

{{% lectures/walkthrough id="3" %}}
How many must be immune to stop measles growing?
<!--slot-->

1.  If each case would infect 12 others, the chain holds level when only 1 in 12
    of them can catch it. So the rest must be immune.

    11 / 12 = 0.92

2.  Do the same for 18.

    17 / 18 = 0.94

{{% lectures/result %}}

More than about 92 to 94 in every
100 people would have to be immune.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$p_c = 1 - \frac{1}{R_0}$$

\(R_0\) is the basic reproduction number and \(p_c\) the share that must be
immune.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
basic <- c(12, 18)
1 - 1 / basic
```

    [1] 0.9166667 0.9444444

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

When enough people are immune, they stand between the sick and those who are
not, and protect them too. This is **herd immunity**, and the share needed is
the **herd immunity threshold**. It is a rough guide and no line painted on the
ground.[^7] It takes for granted that everybody meets everybody alike and
that the immune are spread evenly. A school or village where few are immune can
still have an outbreak while the district as a whole looks safe.

Vaccination makes a child immune without the illness. No vaccine works in every
child, so the share to vaccinate has to be higher than the share to be immune.
How well a vaccine works is measured in [Start with the
Sick](/lectures/community-epidemiology/case-control/).

{{% lectures/deeper %}}
Where the threshold comes from, and why it is rough
<!--slot-->

Call the share of people who are immune <span class="lc-nowrap">\(p\).</span> If contacts are made at random,
only the share \(1 - p\) of a case's contacts can catch the disease, so the
effective number is

$$R = R_0 (1 - p)$$

The chain stops growing when <span class="lc-nowrap">\(R < 1\),</span> which gives <span class="lc-nowrap">\(p > 1 - 1/R_0\).</span> If a
vaccine protects a share \(E\) of those who get it, and protects them fully, the
share to vaccinate is

$$v_c = \frac{1 - 1/R_0}{E}$$

When \(v_c\) is above 1, vaccination with that vaccine alone cannot reach the
threshold.

The assumptions are strong: people mix at random, everybody is as infectious and
as likely to catch it as anybody else, immunity is complete and lasts, and the
immune are spread evenly. Children in a classroom do not mix at random. And
\(R_0\) is not a constant of the germ, so take it from a setting like your own.
Do not take it from the early weeks of our tree, where some were already immune
and the lines are rebuilt.

{{% /lectures/deeper %}}

That protects the village before measles arrives. What if it is already there?

## Before the rash gives it away

A health office has three tools against a running chain.

- **Contact tracing**: list everyone who was near a sick person while they could
  pass it on, and watch them.
- **Isolation**: keep those who are sick apart from others.
- **Quarantine**: keep apart those who were exposed and are still well, for as
  long as they might fall ill.

The difficulty is the clock. Measles starts like a bad cold, with fever and a
cough, and the rash that names it comes later.

In Hagelloch the rash came 4 days after the first symptoms (the
median, the value in the middle). The later analysis assumed that a child could
pass measles on from the day before first feeling ill. If so, by the day
of the rash the typical child had already had about 5 days to
pass it on. A health worker who waits for the rash is days behind.

Watching must also last. In this village 7 to 16 days lay
between one child falling ill and the next, so a contact who is still well after
a week is not yet in the clear. For the exact number of days, follow the guidance
for that disease.

{{% lectures/code %}}

``` r
wait <- as.numeric(measles$rashed - measles$ill)
mean(wait)
```

    [1] 3.946809

``` r
median(wait)
```

    [1] 4

{{% /lectures/code %}}

## Will it stop?

Who gave it to whom? Probably as in our tree, which was rebuilt long
afterwards.

Will it stop? Yes, once each case passes it, on average, to fewer than one
other. In
Hagelloch that happened because the children who could catch it were nearly used
up, and 12 of them died. That share belongs to 1861 and is not the
risk of a child with measles today. A health office wants the chain to fail for
the better reason: enough children immune before the first case arrives.

The health officer closes the file. "Infections come and go in weeks. High blood
pressure takes years to hurt anybody. How do we study something so slow?"

That takes people who were examined once and then followed for a long time. It
is the next chapter, [Eleven Years Later](/lectures/community-epidemiology/cohort/).

[^1]: Pfeilsticker, A. (1863), and Oesterle, H. (1992), doctoral theses,
    University of Tübingen. The file is `measles_hagelloch_1861` from the R
    package `outbreaks` (GPL), and you can
    [download it](/lectures/data/measles.csv).

[^2]: Described, and analysed again, by Groendyke, C., Welch, D., &
    Hunter, D. R. (2012). A network-based analysis of the 1861 Hagelloch measles
    data. *Biometrics*, 68(3), 755-765.
    <https://doi.org/10.1111/j.1541-0420.2012.01748.x>. This is the "later
    analysis" of this chapter. It counts the 188 as all the children who could
    catch measles, and takes each to be infectious from the day before the first
    symptoms until three days after the rash.

[^3]: Lloyd-Smith, J. O., Schreiber, S. J., Kopp, P. E., & Getz, W. M.
    (2005). Superspreading and the effect of individual variation on disease
    emergence. *Nature*, 438, 355-359. <https://doi.org/10.1038/nature04153>

[^4]: Wallinga, J., & Teunis, P. (2004). Different epidemic curves for
    severe acute respiratory syndrome reveal similar impacts of control
    measures. *American Journal of Epidemiology*, 160(6), 509-516.
    <https://doi.org/10.1093/aje/kwh255>

[^5]: Fine, P. E. M. (2003). The interval between successive cases of an
    infectious disease. *American Journal of Epidemiology*, 158(11), 1039-1047.
    <https://doi.org/10.1093/aje/kwg251>

[^6]: Guerra, F. M., Bolotin, S., Lim, G., et al. (2017). The basic
    reproduction number (R0) of measles: a systematic review. *The Lancet
    Infectious Diseases*, 17(12), e420-e428.
    <https://doi.org/10.1016/S1473-3099(17)30307-9>

[^7]: Fine, P., Eames, K., & Heymann, D. L. (2011). "Herd immunity": a rough
    guide. *Clinical Infectious Diseases*, 52(7), 911-916.
    <https://doi.org/10.1093/cid/cir007>
