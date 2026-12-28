---
title: Old Is Not Sick
description: >-
  More people die in Japan than in Indonesia, for every thousand who live there.
  In every age group it is the other way round. How can both be true?
date: 2025-01-18T00:00:00.000Z
weight: 30
tags:
  - epidemiology
  - standardisation
  - r
math: true
aliases:
  - /lectures/comm-epid/standardisation/
  - /lectures/comm-epid/standardisation/slide/
params:
  kind: lecture
---


"More people die in Japan than here, for every thousand who live there," says
the health officer, who answers for the health of everybody in our district.
In 2019, Japan lost 12.4 people out of every 1,000. Indonesia
lost 6.7. "So we are healthier?"

Our district, in Indonesia, is invented. These two numbers are not: they are
estimates for two whole countries in the year before the pandemic, a little off
the official figures.[^1] The question behind them returns whenever two
places are compared. Is this place sicker, or only older?

{{% lectures/code %}}

``` r
deaths <- read.csv("../../data/deaths.csv")
idn <- subset(deaths, country == "IDN")
jpn <- subset(deaths, country == "JPN")
head(idn[, c("age", "people", "rate")])
```

      age   people       rate
    1   0 23202326 0.00445420
    2   5 24458610 0.00057865
    3  10 23436868 0.00043176
    4  15 22108747 0.00084907
    5  20 22211785 0.00137080
    6  25 21286254 0.00168950

``` r
crude <- function(x) 1000 * sum(x$people * x$rate) / sum(x$people)
c(Indonesia = crude(idn), Japan = crude(jpn))
```

    Indonesia     Japan 
     6.736977 12.422409 

{{% /lectures/code %}}

## Japan loses more people

The obvious first try is what the health officer did. Indonesia has more than
twice as many people as Japan, so counts of deaths cannot be compared. We
divide, as in [Count, Then Divide](/lectures/community-epidemiology/frequency/): all the
deaths of a year by all the people.

The result is the **crude death rate**: deaths in a year for every 1,000
people, everybody thrown in together. "Crude" is no insult. It means that
nothing has been adjusted. As a statement about funerals it is right: out of
1,000 people, Japan did have more. As a statement about health it has a problem.

## In every age group, the order flips

Compare like with like: small children with small children, people of 70 with
people of 70. A death rate for one age group is an **age-specific rate**. We
have 17 groups, mostly five years wide, from "under 5" to "80 and over".

<figure id="fig-ages">
<img src="figures/fig-ages-1.svg" alt="Death rates by age for Indonesia and Japan in 2019, on a scale that rises tenfold at each step. Both lines fall after early childhood and then climb steadily with age. The line for Indonesia lies above the line for Japan in every age group. On this scale the gap is widest in small children and narrowest at 80 and over." loading="lazy">
<figcaption>Figure 1: In every age group the death rate is higher in Indonesia. Each step up the side is ten times the one below.</figcaption>
</figure>

<a href="#fig-ages" class="quarto-xref">Figure 1</a> shows it. In all 17 groups,
Indonesia's rate is the higher one. Under the age of 5 it is nearly
9 times Japan's. At 80 and over, where the two are closest,
it is still 1.6 times.

So Japan loses more people out of 1,000, although in each age group a smaller
share of them died. Both statements are true. Something other than the risk at
each age must be pushing Japan's total up.

{{% lectures/code %}}

``` r
ratio <- idn$rate / jpn$rate
sum(idn$rate > jpn$rate)
```

    [1] 17

``` r
range(ratio)
```

    [1] 1.639218 8.718511

``` r
deaths$place <- ifelse(deaths$country == "IDN",
                       "Indonesia", "Japan")
```

``` r
library(ggplot2)
pair <- c(Indonesia = "#0f7981", Japan = "#8a4b00")
ggplot(deaths, aes(age, 1000 * rate, colour = place)) +
  geom_line(aes(linetype = place), linewidth = 0.8) +
  geom_point(aes(shape = place), size = 2.5) +
  scale_colour_manual(values = pair) +
  scale_x_continuous(breaks = seq(0, 80, 20)) +
  scale_y_log10(breaks = c(0.1, 1, 10, 100),
                labels = c("0.1", "1", "10", "100")) +
  labs(x = "Age (start of each group)",
       y = "Deaths per 1,000 a year",
       colour = NULL, linetype = NULL, shape = NULL)
```

{{% /lectures/code %}}

## Japan is a much older country

Look at who is there to die. Death is rare at 20 and common at 80, in both
countries. A country with many old people will count many deaths, even if each
of its old people is doing well.

<figure id="fig-people">
<img src="figures/fig-people-1.svg" alt="Two bar charts of the share of people in each age group, Indonesia above and Japan below. Indonesia's bars are tallest for children and young adults and shrink steadily towards old age. Japan's bars are low for children, high in the forties and around 70, and highest of all at 80 and over." loading="lazy">
<figcaption>Figure 2: Indonesia is mostly young. In Japan a large share of the people are 65 or older, right of the dashed line.</figcaption>
</figure>

The two shapes in <a href="#fig-people" class="quarto-xref">Figure 2</a> could hardly differ more. The crude rate takes the
death rate of each age and counts it as heavily as there are people of that age.
It mixes two things: how often people die, and how old they are. We can watch
the mixing happen with three broad age groups, few enough to do by hand.

{{% lectures/walkthrough id="1" %}}
Why does Japan's total come out higher?
<!--slot-->

1.  Find the death rate of each group, per 1,000 in a year. First Indonesia,
    then Japan.

    Under 40: 1.72 and 0.33

    40 to 64: 7.17 and 2.61

    65 and over: 55.6 and 39.9

2.  Picture 1,000 people of each country, with that country's own mix of ages.
    Count the three groups, youngest first.

    Indonesia: 656, 279, 65

    Japan: 378, 336, 286

3.  Count the deaths among Indonesia's 1,000: each group times its rate, divided
    by 1,000.

    656 × 1.72 / 1,000 = 1.1

    279 × 7.17 / 1,000 = 2.0

    65 × 55.6 / 1,000 = 3.6

4.  Add them, then do the same for Japan.

    Indonesia: 1.1 + 2.0 + 3.6 = 6.7

    Japan: 0.1 + 0.9 + 11.4 = 12.4

{{% lectures/result %}}

Japan's rate is lower in all three groups, and its total is higher. Of its
1,000 people, 286 are 65 or older, where deaths are common.
Indonesia has 65.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
deaths$band <- cut(deaths$age, c(0, 40, 65, Inf), right = FALSE,
                   labels = c("under 40", "40 to 64",
                              "65 and over"))
deaths$dead <- deaths$people * deaths$rate
broad <- aggregate(cbind(people, dead, standard) ~ band + country,
                   data = deaths, FUN = sum)
broad$rate <- round(1000 * broad$dead / broad$people, 2)
# of 1,000 people of the country, how many are in each group
broad$of1000 <- round(1000 * ave(broad$people, broad$country,
                                 FUN = prop.table))
here <- subset(broad, country == "IDN")
there <- subset(broad, country == "JPN")
data.frame(band = here$band,
           rate_IDN = here$rate, rate_JPN = there$rate,
           IDN = here$of1000, JPN = there$of1000)
```

             band rate_IDN rate_JPN IDN JPN
    1    under 40     1.72     0.33 656 378
    2    40 to 64     7.17     2.61 279 336
    3 65 and over    55.62    39.89  65 286

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Those totals are the two crude rates again. The arithmetic is fine. The
comparison is unfair, because the two crowds are not alike.

{{% lectures/takeaway %}}

A crude death rate mixes two things: how likely people are to die at each age,
and how old they are.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
deaths$percent <- 100 * ave(deaths$people, deaths$country,
                            FUN = prop.table)
ggplot(deaths, aes(age + 2.5, percent, fill = place)) +
  geom_col(width = 4.4) +
  geom_vline(xintercept = 65, linetype = "dashed") +
  scale_fill_manual(values = pair, guide = "none") +
  scale_x_continuous(breaks = c(0, 20, 40, 65, 80)) +
  facet_wrap(~place, ncol = 1) +
  labs(x = "Age (years; the last bar is 80 and over)",
       y = "Share of the people (%)")
```

{{% lectures/then %}}
Why does Japan's total come out higher?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Lend both countries the same people

To find out which of two runners is faster, we let them run the same course.
Here the course is the mix of ages. Suppose both countries had exactly the same
people, so many children, so many grandparents, and each kept its own death
rates. Any difference left could not come from age mix.

Such a borrowed set of people is a **standard population**. The World Health
Organization (WHO) made one to look like the average population of the world
expected from 2000 to 2025.[^2] It is a list of shares by age, not a real
country.

{{% lectures/walkthrough id="2" %}}
What if both countries had the same people?
<!--slot-->

1.  Borrow 1,000 people of the standard population. Youngest group first, they
    are:

    655, 263 and 82

2.  Give them Indonesia's three rates from before.

    1.1 + 1.9 + 4.6 = 7.6

3.  Give the very same people Japan's rates.

    0.2 + 0.7 + 3.3 = 4.2

{{% lectures/result %}}

With the same people, Indonesia has 7.6 deaths
per 1,000 and Japan 4.2. The order has turned
round.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{standardised rate} = \frac{\sum_i w_i r_i}{\sum_i w_i}$$

\(r_i\) is the death rate of age group \(i\) in the country, and \(w_i\) the
number of people of that age in the standard population. The sign \(\sum\) means
"add up over all the groups".

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
# the same 1,000 people for both countries
lent <- round(1000 * here$standard / sum(here$standard))
lent
```

    [1] 655 263  82

``` r
sum(lent * here$rate) / 1000   # Indonesia
```

    [1] 7.57315

``` r
sum(lent * there$rate) / 1000  # Japan
```

    [1] 4.17356

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

This is **direct standardisation**: the rates of each place, applied to one
standard set of people. The result is a **directly standardised rate**, here
standardised for age.

Three groups are handy, but they are wide. Japan's "65 and over" are much older
than Indonesia's: 31 in 100 of
them are 80 or more, against
15 in 100. Some of age is still
hiding inside the group, and it counts against Japan. With all 17 groups, the
standardised rates are 8.0 for Indonesia
and 3.2 for Japan. Those are the ones to
quote.

<figure id="fig-order">
<img src="figures/fig-order-1.svg" alt="Dot chart of deaths per 1,000 people in 2019. With each country's own ages, Indonesia is at 6.7 and Japan at 12.4. With both on the World Health Organization standard population, Indonesia is at 8.0 and Japan at 3.2." loading="lazy">
<figcaption>Figure 3: With its own ages, Japan has more deaths per 1,000. With the same ages, Indonesia has far more.</figcaption>
</figure>

<a href="#fig-order" class="quarto-xref">Figure 3</a> is the whole story in four dots.

{{% lectures/keynumber %}}
2.5
<!--slot-->

times as high: Indonesia's death rate compared with Japan's in 2019, once both
are given the same ages, those of the WHO standard.

{{% /lectures/keynumber %}}

One warning before the health officer writes that down.
8.0 is not a death rate that anybody in
Indonesia lived through. It is what the rate *would be* in a population that
does not exist. To know how many beds or nurses a place needs, use the real
counts and the crude rate.

{{% lectures/code %}}

``` r
standardised <- function(x, people) {
  1000 * sum(x$rate * people) / sum(people)
}
c(Indonesia = standardised(idn, idn$standard),
  Japan = standardised(jpn, jpn$standard))
```

    Indonesia     Japan 
     7.987175  3.231208 

``` r
views <- c("Own ages\n(crude)", "Same ages\n(standardised)")
flip <- data.frame(
  view = factor(rep(views, each = 2), levels = rev(views)),
  place = rep(c("Indonesia", "Japan"), 2),
  rate = c(crude(idn), crude(jpn),
           standardised(idn, idn$standard),
           standardised(jpn, jpn$standard)))
ggplot(flip, aes(rate, view, colour = place)) +
  geom_line(aes(group = view), colour = "grey60") +
  geom_point(aes(shape = place), size = 4) +
  geom_text(aes(label = sprintf("%.1f", rate)), vjust = -0.9,
            show.legend = FALSE) +
  scale_colour_manual(values = pair) +
  scale_x_continuous(limits = c(0, 14)) +
  scale_y_discrete(expand = expansion(add = c(0.4, 0.8))) +
  labs(x = "Deaths per 1,000 a year", y = NULL,
       colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## Whose people shall we borrow?

Why the WHO's people and not others? We could just as well give both countries
Indonesia's ages, or Japan's.

{{% lectures/table id="tbl-choice" %}}

<div class="table-scroll">

| Whose ages  | Indonesia | Japan | Ratio |
|:------------|----------:|------:|------:|
| World (WHO) |       8.0 |   3.2 |   2.5 |
| Indonesia's |       6.7 |   2.6 |   2.6 |
| Japan's     |      25.2 |  12.4 |   2.0 |

</div>

<!--slot-->
Table 1: Deaths per 1,000 a year, using all 17 age groups. Every number depends on whose ages are borrowed.
{{% /lectures/table %}}

In <a href="#tbl-choice" class="quarto-xref">Table 1</a>, Indonesia's rate runs from
6.7 to 25.2 without
anybody's risk changing. The ratio between the countries moves too, from
2.0 to 2.6 times. Japan's old
crowd gives much weight to old age, where the two countries are closest.

Indonesia comes out higher every time, and here it has to: its rate is higher in
every group, so no mix of ages could turn the order round. The WHO's own paper on its
standard calls the choice of a standard arbitrary. So say
which one you used, and never set a rate made with one standard beside a rate
made with another.

{{% lectures/code %}}

``` r
mixes <- list("World (WHO)" = idn$standard,
              "Indonesia's" = idn$people,
              "Japan's" = jpn$people)
choice <- data.frame(
  ages = names(mixes),
  Indonesia = sapply(mixes, standardised, x = idn),
  Japan = sapply(mixes, standardised, x = jpn),
  row.names = NULL)
choice$ratio <- choice$Indonesia / choice$Japan
choice
```

             ages Indonesia     Japan    ratio
    1 World (WHO)  7.987175  3.231208 2.471885
    2 Indonesia's  6.736977  2.564528 2.626986
    3     Japan's 25.245176 12.422409 2.032229

{{% /lectures/code %}}

## Turn the question round

Direct standardisation needs a death rate for every age group of the place we
study. A small district often cannot give a steady one. Imagine 30,000 people with
Indonesia's ages and death rates. In a year, about
2,700 of them would be 5 to 9 years old, and only about
2 of those would be expected to die. One death
more or fewer would move that rate a long way.

So we turn the question round. Borrow the *rates* instead of the people. Take
Japan's death rates as the yardstick, and ask how many deaths Indonesia would
have had if its own people had died at those rates.

{{% lectures/walkthrough id="3" %}}
How many deaths would Indonesia have at Japan's rates?
<!--slot-->

1.  Count Indonesia's people in the three groups, in millions.

    178.8, 76.0 and 17.7

2.  Apply Japan's rates. Millions of people times deaths per 1,000 gives
    thousands of deaths.

    178.8 × 0.33 = 59

    76.0 × 2.61 = 198

    17.7 × 39.9 = 706

3.  Add them up. These are the **expected deaths**, in thousands.

    59 + 198 + 706 = 963

4.  Set the deaths that Indonesia did have, as estimated, against them.

    1,836 / 963 = 1.91

{{% lectures/result %}}

Indonesia had about 1.9 times the deaths that
Japan's rates would give its people.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
millions <- round(here$people / 1e6, 1)
yardstick <- round(there$rate, c(2, 2, 1))
expected <- round(millions * yardstick)  # thousands of deaths
observed <- round(sum(here$dead) / 1000)
millions
```

    [1] 178.8  76.0  17.7

``` r
expected
```

    [1]  59 198 706

``` r
c(observed = observed, expected = sum(expected),
  ratio = observed / sum(expected))
```

       observed    expected       ratio 
    1836.000000  963.000000    1.906542 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That ratio of observed to expected deaths is the **standardised mortality
ratio**, or **SMR**, and the method is **indirect standardisation**. An SMR of 1
means as many deaths as the yardstick predicts; above 1 means more. Many reports
multiply it by 100.

The wide groups mislead again. With all 17, the expected deaths are
699 thousand, not 963, and the
SMR is 2.6. To work out an SMR for a district
you need only its total number of deaths, its people by age, and the yardstick's
rates.

The price is that an SMR compares a place with the yardstick. It does not
safely compare two places with each other, because each SMR is weighted by its
own people's ages, as the next box shows.

{{% lectures/deeper %}}
Why two SMRs should not be compared
<!--slot-->

Take Indonesia's death rates and give them to two different sets of people:
Indonesia's own, and Japan's. The second is a place that does not exist, where
everybody has Indonesia's risk at their age but the population is as old as
Japan's. Both are measured against the same yardstick, Japan's rates.

With its own people the SMR is 2.63. With
Japan's people it is 2.03. No one's risk
differs between the two. The gap comes from age alone, the very thing we set out
to remove.

It happens because Indonesia's rates are not the same multiple of Japan's at all
ages: 8.7 times under 5, 1.6 times at 80 and over.
An old population puts its weight where the multiple is small. If the multiple
were the same at every age, the two SMRs would agree.

To compare several districts with each other, standardise them directly to one
standard if their deaths are numerous enough. If not, show their SMRs, say that
each is against the yardstick only, and check how much their age mixes differ.

{{% lectures/code %}}

``` r
smr <- function(rate, people) {
  sum(people * rate) / sum(people * jpn$rate)
}
c(young_place = smr(idn$rate, idn$people),
  old_place = smr(idn$rate, jpn$people))
```

    young_place   old_place 
       2.626986    2.032229 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
children <- 30000 * idn$people[2] / sum(idn$people)
c(children = children, deaths = children * idn$rate[2])
```

       children      deaths 
    2692.795934    1.558186 

{{% lectures/then %}}
How many deaths would Indonesia have at Japan's rates?
{{% /lectures/then %}}

``` r
expected_all <- sum(idn$people * jpn$rate)
observed_all <- sum(idn$people * idn$rate)
c(observed_thousands = observed_all / 1000,
  expected_thousands = expected_all / 1000,
  SMR = observed_all / expected_all)
```

    observed_thousands expected_thousands                SMR 
           1835.754695         698.806555           2.626986 

{{% lectures/then %}}
Why two SMRs should not be compared
{{% /lectures/then %}}
{{% /lectures/code %}}

## When one number hides too much

Indonesia and Japan are an easy pair, with one country higher in every group.
Now take two towns with invented death rates, split only into young and old.

Town A has 2 deaths per 1,000 among the young and 40 among the old. Town B has 4
and 30. A is better for the young, B for the old.

{{% lectures/table id="tbl-towns" %}}

<div class="table-scroll">

| Borrowed people | Town A | Town B |
|:----------------|-------:|-------:|
| 9 in 10 young   |    5.8 |    6.6 |
| 7 in 10 young   |   13.4 |   11.8 |

</div>

<!--slot-->
Table 2: Two invented towns. The choice of standard decides which one looks worse.
{{% /lectures/table %}}

<a href="#tbl-towns" class="quarto-xref">Table 2</a> gives two opposite verdicts from the same towns. When age-specific
rates cross like this, show them age by age. The honest answer is "it depends
how old you are", and no single number can say that.

{{% lectures/takeaway %}}

A standardised rate is for comparing, not for counting. Look at the rates by age
before you trust it.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
towns <- data.frame(age = c("young", "old"),
                    A = c(2, 40), B = c(4, 30)) # invented
towns
```

        age  A  B
    1 young  2  4
    2   old 40 30

``` r
mostly_young <- c(0.9, 0.1)
older <- c(0.7, 0.3)
rbind(mostly_young = sapply(towns[, -1], weighted.mean,
                            w = mostly_young),
      older = sapply(towns[, -1], weighted.mean, w = older))
```

                    A    B
    mostly_young  5.8  6.6
    older        13.4 11.8

{{% /lectures/code %}}

## What we can tell the health officer

Do fewer deaths per 1,000 show that Indonesia is healthier than Japan? No.
Fewer die because Indonesia is younger. At equal ages, its death rate in 2019
was far higher.

The numbers do not say *why*. Food, smoking, money, the distance to a clinic:
we have recorded none of this, only age and death. They are no verdict on how
Indonesia is run. They speak of dying, not of being ill, although the same
method works for the share of people with high blood pressure. And they describe
two countries, not any one district or person.

They are estimates, too. In 2017, researchers wrote that Indonesia had no
complete, accurate and continuous record of its deaths.[^3] So read these
figures as rough. The usual margin of error would not show this doubt: with
over a million deaths it would be tiny, since it covers only the play of
chance.

{{% lectures/deeper %}}
Where the numbers come from, and why they differ from published ones
<!--slot-->

The people by age are the World Bank's figures for 2019. The death rates are
worked out from the World Health Organization's life tables of the same year,
for men and women together. Deaths in this chapter are rates times people, so
they are estimates, not counted certificates.

Our crude rates, 6.7 and 12.4, are near the
published ones but not the same. The World Bank gives 7.6 for Indonesia and 11.2
for Japan.[^4] Ours join two sources that do not agree exactly. Our rate for
"80 and over" is also somewhat too high: it comes from a life table, whose mix
of very old people is not that of the real country. That may explain part of
Japan's higher figure. It cannot explain Indonesia's lower one.

The oldest group does not decide the comparison: Indonesia is higher in every
group. It can move the size of the ratio.

{{% /lectures/deeper %}}

Anyone who has to write such a comparison up will want the formal version too.

{{% lectures/deeper %}}
For a student: the formulas, what they assume, and how to report
<!--slot-->

Call \(d_i\) the deaths and \(n_i\) the people of age group \(i\) in the place
we study, \(w_i\) the standard population, and \(R_i\) the death rate of the
yardstick. Then <span class="lc-nowrap">\(r_i = d_i / n_i\),</span> and

$$\text{DSR} = \frac{\sum_i w_i r_i}{\sum_i w_i}$$

$$\text{SMR} = \frac{\sum_i d_i}{\sum_i n_i R_i}$$

The ratio of two directly standardised rates on the same standard is the
*comparative mortality ratio*. An SMR equals the ratio of the two directly
standardised rates when the standard is the study population itself. So the SMR
of 2.63 is the ratio in the row for
Indonesia's ages in <a href="#tbl-choice" class="quarto-xref">Table 1</a>.

**What is assumed.** The standardised factor here is age alone: sex, income and
the rest stay mixed in. Within each group, age is taken to be spread alike in
the places compared, which fails when groups are wide. Deaths are taken to be
estimated equally well in both. A single ratio describes
all ages well only if the ratios by age are roughly equal. Here they run from
1.6 to 8.7, so the summary is an average of
unlike things. A study of cancer rates found that the older Segi world standard
and the WHO one served about equally well for ratios of standardised
rates.[^5]

**Uncertainty, when deaths are counted.** Treat each count as Poisson, the usual
model for counts of separate events. The variance of the directly standardised
rate is then

$$\text{Var} = \frac{\sum_i w_i^2 \, d_i / n_i^2}{\left(\sum_i w_i\right)^2}$$

For an SMR, take the yardstick as known and put an exact Poisson interval around
the observed count. Suppose, with invented numbers, that a district records 30
deaths where the yardstick expects 20.

The SMR is 1.5, and plausible values run from
1.01 to 2.14 (a 95%
confidence interval). Rates worked out from a life table are not counts, so this
chapter gives none for Indonesia or Japan.

**For a report.** "Death rates for 2019, directly standardised for age to the
WHO World Standard Population using 17 age groups, were
8.0 per 1,000 in Indonesia and
3.2 in Japan (ratio
2.5)."
And for the other method: "Indonesia's SMR against Japan's death rates of 2019
was 2.63
(1.84 million deaths estimated,
0.70 million expected)." With either, show the
age-specific rates.

{{% lectures/code %}}

``` r
made_up <- poisson.test(30, T = 20) # invented counts
made_up$estimate
```

    event rate 
           1.5 

``` r
made_up$conf.int
```

    [1] 1.012044 2.141343
    attr(,"conf.level")
    [1] 0.95

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The health officer reads the note twice. "Older, then, not healthier. Fine. But
nobody comes to me about deaths from everything. They come about one disease.
Take dengue: who catches it, where, and in which months?"

We can now compare places without being fooled by age. Next we look at one
disease closely, in [Who, Where, When](/lectures/community-epidemiology/description/).

[^1]: People by age: World Bank, World Development Indicators,
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). Death rates: from
    the life tables of the
    [World Health Organization](https://www.who.int/data/gho/data/themes/mortality-and-global-health-estimates/ghe-life-expectancy-and-healthy-life-expectancy).
    You can [download the file we use](/lectures/data/deaths.csv).

[^2]: Ahmad, O. B., Boschi-Pinto, C., Lopez, A. D., Murray, C. J. L., Lozano,
    R., & Inoue, M. (2001). *Age standardization of rates: a new WHO standard*.
    GPE Discussion Paper 31. World Health Organization.

[^3]: Wahab, A., Choiriyyah, I., & Wilopo, S. A. (2017). Determining the
    cause of death: mortality surveillance using verbal autopsy in Indonesia.
    *The American Journal of Tropical Medicine and Hygiene*, 97(5), 1461-1468.
    <https://doi.org/10.4269/ajtmh.16-0815>

[^4]: World Bank, World Development Indicators, crude death rate, 2019.

[^5]: Bray, F., Guilloux, A., Sankila, R., & Parkin, D. M. (2002). Practical
    implications of imposing a new world standard population. *Cancer Causes &
    Control*, 13(2), 175-182. <https://doi.org/10.1023/a:1014344519276>
