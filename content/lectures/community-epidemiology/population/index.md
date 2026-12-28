---
title: The People Who Never Came
description: >-
  Almost half of our patients have heart disease. All of them were sent for an
  examination, so the figure cannot be carried to the district. What about the
  people who never came to the clinic?
date: 2025-01-04T00:00:00.000Z
weight: 10
tags:
  - epidemiology
  - selection
  - r
math: true
aliases:
  - /lectures/comm-epid/population/
  - /lectures/comm-epid/population/slide/
params:
  kind: lecture
---


The health officer comes to the heart clinic with a meeting ahead. The officer
answers for everybody who lives in a district in Indonesia that does not exist,
with 96 villages around 8 health centres. The district meeting
will decide what to do first. The officer will have ten minutes and one page
there, and whatever is left off that page is likely to get nothing.

You look after the clinic's numbers. On your desk is its folder of 303
patients, examined at the Cleveland Clinic in the 1980s. In our story they are
the clinic's.

"46 in 100 of our patients have heart disease," says the doctor. "The sick
come to us. Start the page from them."

"And the people who never came?" asks the officer.

The folder cannot say, because everybody in it arrived, and nobody has counted
those who stayed away. The doctor lends you to the health office and keeps the folder. Your first job is to find out **who never reached the clinic**.

The patients in the folder are real people.[^1] The district and everybody in it were made up by a computer.
We call it our district. Each of its health centres is a
*puskesmas*, the public health centre that serves a subdistrict.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
# the label is reversed, see chapter 5 of Biostatistics
heart$disease <- heart$target == 0
table(heart$disease)
```

    FALSE  TRUE 
      165   138 

``` r
mean(heart$disease)
```

    [1] 0.4554455

``` r
binom.test(sum(heart$disease), nrow(heart))$conf.int
```

    [1] 0.3983988 0.5133719
    attr(,"conf.level")
    [1] 0.95

{{% /lectures/code %}}

## The doctor's figure does not travel

The quickest way to fill the page is to carry our figure out of the door. The
district has 20,399 adults, and if 46 in 100 of them had heart
disease, that would be about 9,300 people.

The officer does not believe it. We have no count of heart disease in the
district, so we look at people who were not picked at a clinic, in a large
survey of US households in 2022.[^2] They are no more our district than the
patients are, but nobody had to be ill to get into the survey.

<figure id="fig-two">
<img src="figures/fig-two-1.svg" alt="Two squares of 100 tiles. For our patients 46 tiles are dark, for US adults 5." loading="lazy">
<figcaption>Figure 1: Heart disease among 100 of our patients, found by examination: 46. Of every 100 US adults, told of coronary heart disease: about 5.</figcaption>
</figure>

<a href="#fig-two" class="quarto-xref">Figure 1</a> puts 46 in 100 beside about 5 in 100. The two were not measured the same way.

Our patients had **angiography**, in which dye is put into the heart's arteries
and X-rays are taken. Heart disease here means an artery narrowed by more than
half.[^3] The US figure counts people who had ever been told that they have
coronary heart disease, a disease of those same arteries. It misses any disease
that nobody has looked for. The two also come from different countries and
decades.

{{% lectures/deeper %}}
The two heart figures, checked
<!--slot-->

The US figure uses the survey's weights: some kinds of people are asked more
often than their share of the country, and the weight puts that right. It comes
from 17,264 adults. An honest confidence interval also needs the
survey's design (who was drawn together), which our copy of the file does not
hold, so we give none. With so many people, chance is small beside this gap.

Our patients are older than US adults and more often men. To see whether that
explains the gap, give each US group of sex and age the same weight that it has
in the folder.

The result is 5.0 in 100, against 4.7 for all
adults. The method is called standardisation, and it has
[its own chapter](/lectures/community-epidemiology/standardisation/). It does not mend the
other differences: examination against being told, two definitions, two decades.

This copy of the folder holds one patient twice. Counting that row once leaves
46 in 100.

{{% lectures/code %}}

``` r
bands <- c(18, 45, 55, 65, Inf)
cut_age <- function(x) cut(x, bands, right = FALSE)
cell <- function(d) interaction(d$sex, cut_age(d$age))
told <- sapply(split(adult, cell(adult)),
               function(d) weighted.mean(d$heart, d$weight))
mix <- table(cell(heart)) / nrow(heart)
p_matched <- sum(told * mix[names(told)])
p_matched
```

    [1] 0.04953494

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Age and sex do not explain the gap, since US adults of the same ages and sexes
as our patients still come to about 5 in 100. What is certain is that these patients were having their arteries examined,[^4]
and nobody is sent for that without a reason. Some made-up round numbers show
what a reason to be sent can do.

{{% lectures/walkthrough id="1" %}}
How can 5 in 100 become 46 in 100?
<!--slot-->

1.  Take 1,000 adults, of whom 50 have heart
    disease. That is 5 in 100.

2.  Heart disease gives a strong reason to be examined. Say 30 of the
    50 who have it are sent.

3.  Few of the others are sent, say 35 of the
    950, with complaints that turn out to be something
    else.

4.  Now look only at those who arrived.

    30 / (30 + 35) =
    46%

{{% lectures/result %}}

The clinic sees 46 in 100 with heart disease, the
street has 5, and nobody made a mistake.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
street <- c(ill = 50, well = 950) # invented: 1,000 adults
sent <- c(ill = 30, well = 35)    # how many reach the examination
sent / street                     # chance of being sent
```

           ill       well 
    0.60000000 0.03684211 

``` r
sent["ill"] / sum(sent)           # share ill among those sent
```

          ill 
    0.4615385 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

We chose these numbers to land on our figure. They show that referral alone can
do it. They cannot show that it did.

Our own figure carries some chance as well. For patients sent for this
examination, plausible values run from 40 to 51 in 100 (a
95% confidence interval, which takes the patients as independent draws from such
people). More patients would narrow it, and it would still say nothing about
people who were never sent.

{{% lectures/deeper %}}
The formal version, and how to report it
<!--slot-->

Call \(p\) the share with disease in the population, \(s_1\) the chance that
somebody with the disease gets into the study, and \(s_0\) the chance for
somebody without it. The share among those in the study is

$$p^* = \frac{p\,s_1}{p\,s_1 + (1-p)\,s_0}$$

With odds, meaning those with the disease divided by those without, it is
shorter:

$$\frac{p^*}{1-p^*} = \frac{p}{1-p} \times \frac{s_1}{s_0}$$

So \(p^* = p\) only when <span class="lc-nowrap">\(s_1 = s_0\),</span> when disease does not change who gets in.
In the walkthrough \(s_1 / s_0\) is
16.

To correct a clinic figure you need that ratio, and a clinic's own records do not
hold it, because they hold nobody who stayed away. It also has to be assumed the
same for everybody, or worked out group by group.

A sentence for a report: "Of 303 patients undergoing angiography at the
Cleveland Clinic, 138 (46%, exact 95% confidence interval
40 to 51%) had a major artery narrowed by more than half.
The figure describes patients referred for this examination and no general
population." Say also how patients were referred, over which dates, and who was
left out. The STROBE checklist lists what an observational study should report.[^5]

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
meps <- read.csv("../../data/meps.csv")
adult <- meps[meps$age >= 18 & !is.na(meps$age) &
                !is.na(meps$heart), ]
nrow(adult)
```

    [1] 17264

``` r
# each person counts for as many people as the survey weight says
p_usa <- weighted.mean(adult$heart, adult$weight)
p_usa
```

    [1] 0.04703583

``` r
library(ggplot2)
who <- c("Our patients\n(examined)", "US adults\n(told)")
ill <- round(100 * c(mean(heart$disease), p_usa))
tiles <- data.frame(
  x = rep(1:10, 20), y = rep(rep(1:10, each = 10), 2),
  group = factor(rep(who, each = 100), levels = who),
  disease = c(1:100 <= ill[1], 1:100 <= ill[2])
)
ggplot(tiles, aes(x, y, fill = disease)) +
  geom_tile(width = 0.85, height = 0.85) +
  scale_fill_manual(values = c("#dadbdb", "#8a4b00"),
                    guide = "none") +
  facet_wrap(~group) +
  coord_equal() +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% lectures/then %}}
The two heart figures, checked
{{% /lectures/then %}}
{{% lectures/then %}}
How can 5 in 100 become 46 in 100?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Most of it is out of sight

An iceberg shows a small tip and keeps the rest under water. In a district, the
tip is the sick whom a health centre knows about.

We have no heart disease to count in ours, but we have blood pressure, measured
in all 20,399 adults, which no real district could manage. Pressure is
written as two numbers, such as 140/90 mm Hg (millimetres of mercury). A person
here counts as having **high blood pressure** with an upper number of 140 or
more or a lower one of 90 or more, and also if they were ever told they have it
or are being treated for it.

<figure id="fig-iceberg">
<img src="figures/fig-iceberg-1.svg" alt="An iceberg built of tiles. Above the water line 7 tiles for people on treatment. Below it 2 told but not treated and 24 never told." loading="lazy">
<figcaption>Figure 2: Simulated district: of 100 adults, 33 have high blood pressure, drawn here. Only 7 are on treatment.</figcaption>
</figure>

The district's records hold no visits, so we take treatment as our nearest sign
of somebody a health centre has seen. Some people visit and go home untreated, and some get their medicine
elsewhere, so the match is rough.
<a href="#fig-iceberg" class="quarto-xref">Figure 2</a> draws the iceberg on that footing.

{{% lectures/keynumber %}}
73 in 100
<!--slot-->

adults with high blood pressure in the district have never been told that they
have it.

{{% /lectures/keynumber %}}

Staying away is no failing of theirs, as high blood pressure often causes no
complaint at all. Now suppose the district office counted only the patients on
treatment.

{{% lectures/walkthrough id="2" %}}
What if we counted only the people on treatment?
<!--slot-->

1.  Count the adults on treatment for high blood pressure, and divide by all
    adults.

    1,419 / 20,399 =
    7.0 in 100

2.  Count everybody with high blood pressure, seen or not.

    6,699 / 20,399 = 32.8 in 100

{{% lectures/result %}}

The count through treatment is about 5 times too small.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
n_treated <- sum(district$treated)
n_treated / nrow(district) # counted through treatment
```

    [1] 0.06956223

``` r
mean(district$high)        # everybody, measured and asked
```

    [1] 0.3283985

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

So the clinic can mislead in two directions, with a share of the sick far too
high for the street and a count of them far too low for the district.

{{% lectures/table %}}
<div class="table-scroll">

| With high blood pressure       | All | On treatment |
|:-------------------------------|----:|-------------:|
| Average age (years)            |  51 |           54 |
| Younger than 45                | 36% |          29% |
| Average upper pressure (mm Hg) | 146 |          138 |

</div>
<!--slot-->
Simulated district: the treated do not look like all who have high blood pressure.
{{% /lectures/table %}}

Those on treatment are older, and their readings are lower, since treatment
brings pressure down. A district judged from them would seem to have lower
pressure than it has. Distance counts too. In villages within 3 km of a health
centre 24 in 100 of those with high blood pressure are treated, and beyond
10 km only 11. Those far villages are poorer as well. The levels here were
set near a national survey of Indonesia in 2023, but an invented district is no
evidence about Indonesia.[^6]
[Screening](/lectures/community-epidemiology/screening/) follows how people drop
out between having a disease and controlling it.

{{% lectures/code %}}

``` r
district <- read.csv("../../data/district.csv") # simulated
district$high <- with(district,
  sbp >= 140 | dbp >= 90 | told == 1 | treated == 1)
nrow(district)
```

    [1] 20399

``` r
mean(district$high)
```

    [1] 0.3283985

``` r
high <- district[district$high, ]
c(all = nrow(high), told = sum(high$told),
  treated = sum(high$treated))
```

        all    told treated 
       6699    1781    1419 

``` r
# rows of 1, 2, 3, ... tiles; the water starts a new row
# join: tiles too few for a further row widen the last one
rows <- function(n, width, join = FALSE) {
  out <- NULL
  while (n > 0) {
    k <- if (join && n < 2 * width + 1) n else min(n, width)
    out <- rbind(out, data.frame(x = seq_len(k) - (k + 1) / 2,
                                 row = width))
    n <- n - k
    width <- width + 1
  }
  out
}
tip <- rows(ice[1], 1, join = TRUE)
below <- rows(ice[2] + ice[3], max(tip$row) + 1)
berg <- rbind(tip, below)
berg$y <- -berg$row - ifelse(berg$row > max(tip$row), 0.7, 0)
kinds <- c("on treatment", "told, not treated", "never told")
berg$kind <- rep(kinds, ice[1:3])
# one label beside the first row of each kind
first <- aggregate(y ~ kind, berg, max)
first$y[first$kind == "never told"] <- min(berg$y) + 1
first$text <- paste0(c(ice[3], ice[1], ice[2]), " ", first$kind)
water <- -max(tip$row) - 0.85
ggplot(berg, aes(x, y)) +
  geom_tile(aes(fill = kind), width = 0.88, height = 0.88) +
  geom_hline(yintercept = water, linetype = "dashed",
             colour = "#484d54") +
  geom_text(data = first, aes(x = 4.8, label = text), hjust = 0) +
  annotate("text", x = -5, y = water + 0.5, label = "seen",
           hjust = 0) +
  annotate("text", x = -5, y = water - 0.5, label = "unseen",
           hjust = 0) +
  scale_fill_manual(values = c("on treatment" = "#8a4b00",
    "told, not treated" = "#e3b577", "never told" = "#0f7981"),
    guide = "none") +
  coord_equal(xlim = c(-5, 12.5), clip = "off") +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% lectures/then %}}
What if we counted only the people on treatment?
{{% /lectures/then %}}

``` r
seen <- high[high$treated == 1, ]
describe <- function(d) c(age = mean(d$age),
  under45 = mean(d$age < 45), upper = mean(d$sbp))
rbind(all = describe(high), treated = describe(seen))
```

                 age   under45    upper
    all     50.78430 0.3639349 145.5286
    treated 54.38689 0.2917548 138.0951

``` r
villages <- read.csv("../../data/villages.csv") # simulated
km <- villages$distance[high$village] # to the health centre
far <- cut(km, c(0, 3, 10, Inf))
by_km <- tapply(high$treated, far, mean)
by_km
```

        (0,3]    (3,10]  (10,Inf] 
    0.2434840 0.2100931 0.1075515 

{{% /lectures/code %}}

## Say who you mean

Before a figure goes on the page, the officer wants to know exactly which people
it is about. Picture somebody who studies the fish of a whole lake, but can cast
a net only in one bay, and catches only some of the fish there.

The whole lake is the **target population**, everybody you want to speak about.
The bay is the **source population**, those who could get into your study. The
catch is the **study population**, those who did.

{{% lectures/table %}}
<div class="table-scroll">

| Population | For the officer's question and our folder |
|:-----------------------------------|:-----------------------------------|
| Target | All adults of the district |
| Source | Patients sent for angiography at one American hospital in the 1980s |
| Study | The 303 patients in the folder |

</div>
<!--slot-->
Our source population does not even lie inside our target.
{{% /lectures/table %}}

When the way people get in makes the study's answer differ from the target's, we
have **selection bias**. A bigger catch from the same bay does not cure it. It
gives a more precise answer to another question. Whether a result found in one
group holds in another is called **generalizability**. We take that up in
[Will It Work Here?](/lectures/community-epidemiology/generalizability/)

## The clinic can invent a link

Selection can do more than raise a figure. It can tie together two
things that have nothing to do with each other. Joseph Berkson described this
trap in hospital records in 1946.[^7]

To watch it happen we simulate 10,000 people. Some have a bad knee and
some have poor hearing, 1 in 10 each, handed out separately, so that neither has
anything to do with the other. Each problem gives a 40 in 100 chance of going to
the clinic for it. Anybody may also go for some other reason, with a 5 in 100
chance.

<figure id="fig-berkson">
<img src="figures/fig-berkson-1.svg" alt="Bars of the share with poor hearing. Among everybody: 11 percent with a bad knee, 10 percent without. Among clinic visitors: 15 percent with a bad knee, 49 percent without." loading="lazy">
<figcaption>Figure 3: Simulated people: knees and hearing are unrelated, except among those who came to the clinic.</figcaption>
</figure>

Among everybody, poor hearing is about as common with a bad knee
(11 in 100) as without (10 in 100). Among
the 1,269 who came, it is 15 in 100 against
49 (<a href="#fig-berkson" class="quarto-xref">Figure 3</a>). A doctor who saw only visitors might think
that bad knees protect the ears.

Somebody at the clinic without a bad knee needed
another reason to be there, such as poor hearing, while somebody with a bad knee
had one already. So before believing a link found in patients, ask what brought
them in.

{{% lectures/deeper %}}
Berkson's bias can point either way
<!--slot-->

Let \(s_{11}\) be the chance of getting in with both conditions, \(s_{10}\) and
\(s_{01}\) with one of them, and \(s_{00}\) with neither. If the two are
unrelated in the population, their **odds ratio** (a number that is 1 when there
is no link) among those who get in is

$$\mathrm{OR}^* = \frac{s_{11}\, s_{00}}{s_{10}\, s_{01}}$$

With our chances it is far below 1. If having both made a visit much more likely
than the two reasons would separately, it would be above 1. If
<span class="lc-nowrap">\(s_{11}s_{00} = s_{10}s_{01}\),</span> there is no bias. So the direction cannot be assumed; it
depends on how people come in. In the language of causal diagrams, attending is a
**collider**, something that two causes both lead to, and choosing people by it
opens a path between them. The idea returns in
[confounding](/lectures/community-epidemiology/confounding/).

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(1946)
n <- 10000 # simulated people
knee <- runif(n) < 0.1
hearing <- runif(n) < 0.1
clinic <- runif(n) < 0.05 |    # some other reason
  (knee & runif(n) < 0.4) |    # comes for the knee
  (hearing & runif(n) < 0.4)   # comes for the hearing
everybody <- tapply(hearing, knee, mean)
visitors <- tapply(hearing[clinic], knee[clinic], mean)
rbind(everybody, visitors)
```

                  FALSE      TRUE
    everybody 0.1001779 0.1073559
    visitors  0.4876847 0.1509847

``` r
sum(clinic)
```

    [1] 1269

``` r
panels <- c("Everybody", "Only those at the clinic")
bars <- data.frame(
  group = factor(rep(panels, each = 2), levels = panels),
  knee = rep(c("No bad knee", "Bad knee"), 2),
  share = 100 * c(everybody, visitors)
)
ggplot(bars, aes(share, knee, fill = knee)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(round(share), "%")),
            hjust = -0.2) +
  scale_fill_manual(values = c("#8a4b00", "#0f7981"),
                    guide = "none") +
  facet_wrap(~group, ncol = 1) +
  scale_x_continuous(limits = c(0, 62)) +
  labs(x = "Share with poor hearing (%)", y = NULL)
```

{{% /lectures/code %}}

## A sick person and a sick village

The doctor asks why this patient has high blood pressure. The health officer asks
why one place has so much of it. Geoffrey Rose argued in 1985 that these are
different questions with different answers.[^8]

In our district, compare the villages in and around the town with the
rural ones.

<figure id="fig-shift">
<img src="figures/fig-shift-1.svg" alt="Two overlapping bell-like curves of upper blood pressure with a line at 140. The curve for town villages lies to the right of the rural one. Averages are 132 and 128." loading="lazy">
<figcaption>Figure 4: Simulated district: in town villages the whole spread of upper pressure sits a little higher, and more people are at 140 or above.</figcaption>
</figure>

Most people in either kind of village are below 140, and the two curves in
<a href="#fig-shift" class="quarto-xref">Figure 4</a> largely overlap. Yet the average upper pressure is 132
in town against 128 outside, and the share at 140 or more is
29 in 100 against 23. A small difference in where the
whole curve sits goes with a clear difference in how many are past the line. The
picture does not say why the town curve sits higher.

Suppose, as arithmetic only, that every upper reading in the district were 5 mm
Hg lower. We are not saying that anybody knows how to do that.

The number of adults with an upper reading of 140 or more would fall from
5,173 to 3,499. Trying to move everybody a little is what Rose called the
**population strategy**. Finding those most at risk and treating them, much as a
clinic does, is the **high-risk strategy**. He saw a use for both, and put first
the causes that make a disease common. The catch in moving everybody is that
each person may gain little, a puzzle for [the chapter on burden](/lectures/community-epidemiology/burden/).

Prevention is also sorted into three **levels**. Primary prevention stops a
disease from starting, secondary finds it early and acts, and tertiary limits
the harm of a disease already there.

{{% lectures/code %}}

``` r
villages <- read.csv("../../data/villages.csv") # simulated
district$town <- villages$urban[district$village] == 1
tapply(district$sbp, district$town, mean)
```

       FALSE     TRUE 
    127.9846 131.5249 

``` r
tapply(district$sbp >= 140, district$town, mean)
```

        FALSE      TRUE 
    0.2311422 0.2897160 

``` r
places <- c("Rural", "Town")
district$place <- places[district$town + 1]
ggplot(district, aes(sbp, colour = place, linetype = place)) +
  geom_density(linewidth = 0.9, key_glyph = "path") +
  geom_vline(xintercept = 140, colour = "#484d54") +
  annotate("text", x = 143, y = 0.022, label = "140", hjust = 0) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("solid", "22")) +
  coord_cartesian(xlim = c(85, 195)) +
  labs(x = "Upper pressure (mm Hg)", y = NULL,
       colour = "Villages", linetype = "Villages") +
  theme(axis.text.y = element_blank())
```

``` r
now <- sum(district$sbp >= 140)
lower <- sum(district$sbp - 5 >= 140)
c(now = now, lower = lower, fewer = now - lower)
```

      now lower fewer 
     5173  3499  1674 

{{% /lectures/code %}}

## A diagnosis for a district

The doctor diagnoses a patient. The officer wants the same for the district, a
**community diagnosis**.

{{% lectures/table %}}
<div class="table-scroll">

|  | A patient | A district |
|:-----------------------|:-----------------------|:-----------------------|
| Who | One person who came | Everybody, whether they come or not |
| Looking | History, examination, tests | Records, counts, surveys, talking with people |
| Answer | What is wrong | Which problems, how many, in whom |
| Next | Treatment and follow-up | Priorities, action, counting again |

</div>
<!--slot-->
A diagnosis for one person and for a place.
{{% /lectures/table %}}

A district also has strengths that no patient's chart records, such as village
health volunteers (*kader*) and people who know why their neighbours stay away.
A review of this work speaks of assessing a community's health needs *and* its
assets.[^9]

## What goes on the page

The officer wants to know what can be written down today.

{{% lectures/takeaway %}}

The clinic's 46 in 100 describes patients sent to have their arteries examined.
The district has no figure for heart disease, and 73 in 100 of its adults with high
blood pressure have never been told.

{{% /lectures/takeaway %}}

"So the 46 stays in the clinic," you say to the doctor. "It is nobody's chance
of heart disease out there."

The doctor turns over a few sheets in the folder. "Every one of them was sent,"
says the doctor. "Leave it off the page."

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    Heart Disease. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>, CC BY 4.0.

[^2]: Medical Expenditure Panel Survey, 2022 full year file (HC-243), Agency
    for Healthcare Research and Quality, <https://meps.ahrq.gov>.

[^3]: The description that comes with the data defines disease as more than 50%
    narrowing of the diameter of a major vessel on angiography:
    <https://archive.ics.uci.edu/ml/machine-learning-databases/heart-disease/heart-disease.names>.

[^4]: Detrano, R., Janosi, A., Steinbrunn, W., and others (1989).
    International application of a new probability algorithm for the diagnosis of
    coronary artery disease. *The American Journal of Cardiology*, 64(5),
    304-310. <https://doi.org/10.1016/0002-9149(89)90524-9>.

[^5]: von Elm, E., Altman, D. G., Egger, M., and others (2007). The
    Strengthening the Reporting of Observational Studies in Epidemiology (STROBE)
    statement. *PLoS Medicine*, 4(10), e296.
    <https://doi.org/10.1371/journal.pmed.0040296>.

[^6]: Muharram, F. R., Widyahening, I. S., & Danaei, G. (2025).
    Hypertension care performance in Indonesia: evidence from three waves of
    nationally representative cross-sectional surveys. *BMJ Open*, 15(12),
    e109588. <https://doi.org/10.1136/bmjopen-2025-109588>.

[^7]: Berkson, J. (1946). Limitations of the application of fourfold table
    analysis to hospital data. *Biometrics Bulletin*, 2(3), 47.
    <https://doi.org/10.2307/3002000>.

[^8]: Rose, G. (1985). Sick individuals and sick populations. *International
    Journal of Epidemiology*, 14(1), 32-38. <https://doi.org/10.1093/ije/14.1.32>.

[^9]: Ravaghi, H., Guisset, A.-L., Elfeky, S., and others (2023). A scoping
    review of community health needs and assets assessment: concepts, rationale,
    tools and uses. *BMC Health Services Research*, 23(1), 44.
    <https://doi.org/10.1186/s12913-022-08983-3>.
