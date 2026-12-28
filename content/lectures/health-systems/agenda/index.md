---
title: Why Now?
description: >-
  A bus crash fills the front page and strokes fill none. How a bad condition
  becomes a problem, why the list of problems that get attention is short, when
  a window opens for one of them, and what an analyst can honestly do about it.
date: 2024-06-22T00:00:00.000Z
weight: 80
tags:
  - health-policy
  - r
aliases:
  - /lectures/health-system/agenda/
  - /lectures/health-system/agenda/slide/
params:
  kind: lecture
---


The adviser lays the newspaper on the table. A bus has left the road, fourteen
people are dead, and by noon the minister has promised to check every bus in the
province.

The doctor turns every page. "On Tuesday fourteen people in the province died of
strokes," says the doctor. "Which page are they on?"

They are on none of them. The crash, the newspaper and both fourteens are
**invented**, like the province and its district.

"The minister is right to look at the buses," says the adviser. "Why only buses?"

The health officer has tried. A month ago a table of deaths by cause went
upstairs, twelve columns wide and correct. No answer has come, and the officer is
thinking of sending a longer one. Meanwhile the ministry's call is still open, an
offer of money for one thing to be spent against high blood pressure, which is a
common cause of strokes
([Nobody Runs It](/lectures/health-systems/whole/) tells how it began).

## When a bad thing becomes a problem

Strokes killed people last Tuesday and the Tuesday before. A crash is news, but
people have come to take strokes as they take the weather.

People who study policy keep two things apart. A **condition** is a bad state of
affairs that people live with. It becomes a **problem** only when people see it
as something wrong that somebody should do something about.[^1] A village
that calls its flood bad luck one year and blocked drains the next has the same
water and a new problem. How people see it also points to what should be done,
whether that is warning patients, stocking the clinics or taking salt out of
bread.

A problem then has a second hurdle to pass. The **agenda** is the list of problems
that those who decide, and those around them, are giving serious attention to. It
is short, because a minister's day has only so many hours.

In about 5,000 natural disasters, whether the United States government sent
relief depended partly on what else was in the news, such as the Olympic Games,
which have nothing to do with need. The authors conclude that other news crowds
out the coverage of a disaster.[^2]

The officer's table has two things against it. Nobody upstairs saw a problem in
it, and this week belongs to the bus.

## Two lines, two speeds

"If attention matters," says the adviser, "I should be able to see it." Here we
leave the invented province for **real** figures from the World Bank, for
Indonesia from 2000 to 2019.[^3]

The first measure is child deaths, the number of 1,000 newborns who die before
five. The second is early deaths from four **chronic**, long lasting, kinds of disease:
of heart and blood vessels (strokes included), cancer, diabetes and lung disease.
It says how many of 100 people aged 30 would die of one of these before 70, at
that year's death rates, if nothing else killed them.

<figure id="fig-speeds">
<img src="figures/fig-speeds-1.svg" alt="Two lines from 2000 to 2019, both starting at 100. Child deaths fall steadily to about 42, with a bump in 2004. Early deaths from four chronic diseases stay near 100 until 2010 and end near 93." loading="lazy">
<figcaption>Figure 1: Real data, World Bank, Indonesia. Each line starts at 100 in 2000. The bump in 2004 is the year of the Indian Ocean tsunami.</figcaption>
</figure>
{{% lectures/walkthrough id="1" %}}
How far did each line fall?
<!--slot-->

1.  Child deaths per 1,000 births, in 2000 and in 2019.

    51.4 and 21.8

2.  Early chronic deaths per 100 people aged 30, in the same years.

    25.9 and 24.2

3.  Call each 2000 figure 100, and see what is left in 2019.

    21.8 / 51.4 × 100 = 42

    24.2 / 25.9 × 100 = 93

{{% lectures/result %}}

Child deaths fell by 58 in every hundred, and
early chronic deaths by 7.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
level <- c(child = 100 * last$child / first$child,
           chronic = 100 * last$early / first$early)
round(level)
```

      child chronic 
         42      93 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Counted in people, the gap is milder. Of 100 newborns, 5.1
would die before five in 2000 and 2.2 in 2019. For 100
people aged 30 the early deaths went from 25.9 to
24.2.

Child deaths had attention of a rare kind. The Millennium Development Goals, set
by the world's governments for the years to 2015, asked for a death rate under
five two thirds lower than in 1990.[^4] They had no target for chronic disease.
The goals that followed did: a third less early death from it by 2030.[^5]
Money leaned the same way. In 2007 less than 3 dollars in 100 of health aid went
to chronic diseases.[^6] In Indonesia, though, money from abroad was only
2.9% of health spending in 2000 and
0.6% in 2019.

"There you are," says the adviser. "Attention, then results." The two lines alone
cannot say that, so we look at more countries.

{{% lectures/keynumber %}}
154 of 183
<!--slot-->

countries saw child deaths fall faster than early chronic deaths between 2000 and
2019.

{{% /lectures/keynumber %}}

It holds in 37 of the 57 high income countries
too. Child deaths may simply be easier to push down. If the goals helped, they
were at work everywhere at once, and we have no second world without them.
**The two lines show two speeds and cannot show that attention caused the
difference.** What attention causes is very hard to prove.

{{% lectures/deeper %}}
Two numbers that are not alike
<!--slot-->

The child figure is the chance that a newborn dies before five, from any cause,
per 1,000. The chronic figure is the chance that a 30 year old dies before 70 of
one of four groups of causes, per 100. One covers five years of life and the
other forty. Equal falls in the two would not mean equal effort, or equal lives
saved.

Both are estimates, built from surveys, registers and models. The child series
adds deaths from large disasters on top of its smooth trend, which is why one year
can stick out.[^7] We stop at 2019 to stay clear of the pandemic.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
systems <- read.csv("../files/systems.csv")     # real
idn <- subset(systems, code == "IDN" & year <= 2019 & year >= 2000)
first <- idn[idn$year == 2000, ]
last <- idn[idn$year == 2019, ]
```

``` r
library(ggplot2)
speeds <- rbind(
  data.frame(year = idn$year, y = 100 * idn$child / first$child,
             of = "child"),
  data.frame(year = idn$year, y = 100 * idn$early / first$early,
             of = "chronic"))
words <- data.frame(year = c(2019, 2000), y = c(108, 34),
  of = c("chronic", "child"), side = c(1, 0),
  label = c("early chronic deaths", "child deaths"))
ggplot(speeds, aes(year, y, colour = of, linetype = of)) +
  geom_line(linewidth = 1.2) +
  geom_text(data = words, aes(label = label, hjust = side)) +
  scale_colour_manual(values = c(child = "#0f7981",
                                 chronic = "#8a4b00")) +
  scale_linetype_manual(values = c(child = "solid",
                                   chronic = "longdash")) +
  scale_y_continuous(limits = c(0, 112), breaks = 0:4 * 25) +
  scale_x_continuous(breaks = c(2000, 2005, 2010, 2015, 2019)) +
  labs(x = NULL, y = "Level (2000 = 100)") +
  theme(legend.position = "none")
```

{{% lectures/then %}}
How far did each line fall?
{{% /lectures/then %}}

``` r
keep <- c("code", "income", "child", "early")
both <- na.omit(merge(
  systems[systems$year == 2000, keep],
  systems[systems$year == 2019, keep],
  by = c("code", "income"), suffixes = c("_00", "_19")))
faster <- with(both, child_19 / child_00 < early_19 / early_00)
rich <- both$income == "High income"
c(countries = nrow(both), child_faster = sum(faster),
  rich = sum(rich), rich_child_faster = sum(faster[rich]))
```

            countries      child_faster              rich rich_child_faster 
                  183               154                57                37 

{{% /lectures/code %}}

## Three streams and a window

"So how does anything ever get on?" asks the adviser. The best known answer is
that of John Kingdon, a political scientist. Picture three streams that mostly flow apart.

- The **problem stream** holds what people come to see as wrong. A number that
  moves, or a sudden event such as a crash, can push something into it.
- The **policy stream** holds the solutions that experts and advocates work on.
  Many are ready before anyone has a problem for them.
- The **politics stream** holds the public mood, who has just been elected and
  which groups are pushing.

Now and then an accepted problem, a workable solution and willing politics are
there together. That short time is a **policy window**. The people who push to
join the three are **policy entrepreneurs**. A window can close with nothing
done.

<figure id="fig-streams">
<img src="figures/fig-streams-1.svg" alt="Three wavy lines run from left to right, labelled problem, solution and politics. Far along they come together inside a narrow shaded band labelled window, and then part again." loading="lazy">
<figcaption>Figure 2: A sketch with no data behind it. Three streams run apart and meet for a short time. After Kingdon.</figcaption>
</figure>

Our invented province has a window open and nobody has noticed it. In the
ministry's call a problem is seen and somebody will pay. We have a few weeks to
supply the solution.

{{% lectures/code %}}

``` r
x <- seq(0, 10, by = 0.05)
apart <- 1 - exp(-(x - 7)^2 / 2.5)
stream <- function(height, shift, name) data.frame(x = x,
  y = 2 + apart * (height - 2 + 0.15 * sin(2 * x + shift)),
  of = name)
streams <- rbind(stream(3.3, 0, "problem"),
  stream(2, 2, "solution"), stream(0.7, 4, "politics"))
names_at <- data.frame(x = 0, y = c(3.75, 2.45, 1.15),
  of = c("problem", "solution", "politics"))
ggplot(streams, aes(x, y, colour = of, linetype = of)) +
  annotate("rect", xmin = 6.55, xmax = 7.45, ymin = 0.4,
           ymax = 3.7, fill = "#0f7981", alpha = 0.15) +
  geom_line(linewidth = 1.2) +
  geom_text(data = names_at, aes(label = of), hjust = 0) +
  annotate("text", x = 7, y = 3.95, label = "window") +
  scale_colour_manual(values = c(problem = "#8a4b00",
    solution = "#0f7981", politics = "#484d54")) +
  scale_linetype_manual(values = c(problem = "solid",
    solution = "longdash", politics = "dotdash")) +
  labs(x = "Time", y = NULL) +
  theme(legend.position = "none", axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Scotland, stream by stream

Scotland set a minimum price for each unit of alcohol; what that took is told in
[The Law on the Shelf](/lectures/health-systems/policy/). To find out why it was
taken up, a group of researchers interviewed 36 people involved and tried
Kingdon's streams, among other theories, on the answers.[^8]

{{% lectures/table %}}
<div class="table-scroll">

| Stream | What was in it |
|:------------------------------|:----------------------------------------|
| Problem | A medical journal showed Scottish men's death rates from cirrhosis, a liver disease, more than doubling in about ten years |
| Solution | A floor price, named in 2007 by an alliance of medical colleges, then modelled at a university |
| Politics | A new government in 2007, whose party had objected to alcohol costing less than water |

</div>
<!--slot-->
Three streams behind Scotland's minimum price.
{{% /lectures/table %}}

One civil servant called the graph from that journal the single most compelling
one shown to ministers. Death certificates for 2007 put deaths from alcohol
alone at 25.5 per 100,000 people in Scotland, against
10.6 in England.[^9] The idea of a floor price drew on
Swedish research.[^10] Advocates also moved the talk from young binge drinkers
to how much the whole population drinks.

When the streams first met, the price reached the agenda and went no further. The
government had no majority, and its first bill passed without the price. An
election in 2011 gave it a majority, and the window was open again. The price
became law in 2012.

The streams are much easier to see afterwards than while they are flowing.
Critics also say that they neglect economic interests.

{{% lectures/code %}}

``` r
scotland <- read.csv("../files/scotland.csv")   # real
y2007 <- scotland[scotland$year == 2007, c("place", "rate")]
y2007
```

          place rate
    7   England 10.6
    28 Scotland 25.5
    49    Wales 12.8

``` r
rate <- setNames(y2007$rate, y2007$place)
```

{{% /lectures/code %}}

## Four reasons some causes climb

Kingdon's streams help to explain when a window opens. Jeremy Shiffman and
Stephanie Smith asked why some global health causes win leaders' attention and
money while others do not. Their
four groups of reasons[^11] can be tried on strokes in our province.

{{% lectures/table %}}
<div class="table-scroll">

| Group        | Ask                                    | Our strokes         |
|:-------------|:---------------------------------------|:--------------------|
| The actors   | Who pushes, and together?              | One officer, alone  |
| The ideas    | Is there a story that moves outsiders? | Twelve columns      |
| The politics | Is there an opening?                   | Money for one thing |
| The issue    | Countable, severe, fixable?            | Yes, yes, perhaps   |

</div>
<!--slot-->
Invented. Four groups of reasons, after Shiffman and Smith.
{{% /lectures/table %}}

Strokes do well on the last line and badly on the first two.

{{% lectures/deeper %}}
The four groups hold eleven factors
<!--slot-->
<div class="table-scroll">

| Group | Factors |
|:------------------------------|:----------------------------------------|
| Actor power | a policy community that holds together; leaders; an institution that guides it; pressure from civil society |
| Ideas | a shared view inside the community; a public story that moves those outside |
| Political context | policy windows; how the sector is governed across countries |
| Issue characteristics | credible measures; severity; effective and affordable interventions |

</div>

The framework was built for worldwide campaigns and tried first on the campaign
against mothers' deaths in pregnancy and childbirth, using documents and
interviews. We borrow
it for a province, which is a smaller thing. The authors call it a first version,
and ask others to find out how much weight each factor carries.

In 2007 they counted heart disease, cancer and diabetes among conditions that drew
few global resources for all their deaths. No single factor, they say, is likely to
be necessary or enough.

{{% /lectures/deeper %}}

## The same number, three ways

What the minister hears depends on the **frame**, which is what a thing is said to
be about, which side of a number is shown, and what it is set against. No number
can be said without one.

We take one fact about high blood pressure from the district, whose people
are **simulated**. Few of those who have it keep it under control, which means
taking medicine and measuring below 140 over 90.

<figure id="fig-village">
<img src="figures/fig-village-1.svg" alt="A block of 212 marks. 63 triangles are adults whose high blood pressure is not under control, 6 filled circles have it under control, and the other marks, open circles, do not have high blood pressure." loading="lazy">
<figcaption>Figure 3: Simulated. An average village of the invented district, 212 adults, one mark each.</figcaption>
</figure>
{{% lectures/walkthrough id="2" %}}
Can one fact be said three ways, all of them true?
<!--slot-->

1.  Of 20,399 adults, 6,699 have high blood pressure and
    620 of those have it under control.

    6,699 − 620 = 6,079

2.  **A share.** About 9 in 10 adults with high blood pressure do not have it under
    control.

    6,079 / 6,699 = 91%

3.  **A count.** 6,079 adults in our district have high blood pressure
    that is not under control.

4.  **One person in a village.** In an average village of 212 adults,
    63 are like this. One of them sells vegetables at your market
    and feels perfectly well.

    6,079 / 96 villages = about 63

5.  **A fourth, which misleads.** "Only 3 adults in
    100 have their blood pressure under control."

    620 / 20,399 = 3%

{{% lectures/result %}}

All four are arithmetic. The fourth invites you to think that
97 in 100 have a problem, when it is about
30 in 100, because most adults have nothing to
control.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
treated <- sum(people$treated == 1)
c(pressure = pressure, under = under, loose = loose)
```

    pressure    under    loose 
        6699      620     6079 

``` r
round(c(loose_share = loose / pressure, of_all = under / adults,
        of_treated = under / treated), 3)
```

    loose_share      of_all  of_treated 
          0.907       0.030       0.437 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The same trick can calm. "Of those on medicine,
44 in 100 are under control" is true and sounds half
way there. It leaves out the 5,280 who take nothing.

{{% lectures/deeper %}}
What experiments on framing found
<!--slot-->

Frames move people. In well known experiments, choices reversed when the same
problem, one about lives among them, was worded another way.[^12] In studies
of health workers and the public, a fall given as a share of where it began looked
bigger, and persuaded more, than the same fall given in people.[^13] That is why
our two lines looked further apart than the counts of people did. None of those
studies was of policy makers.

{{% /lectures/deeper %}}

Framing can be done honestly or dishonestly. Our rule of thumb is to show the
listener the other frames afterwards and ask whether they would feel helped or
tricked. An honest frame says what is divided by what, compares like with like and
does not pick the starting year that flatters.

{{% lectures/code %}}

``` r
people <- read.csv("../../data/district.csv")     # simulated
villages <- read.csv("../../data/villages.csv")   # simulated
high <- with(people,
  sbp >= 140 | dbp >= 90 | told == 1 | treated == 1)
ok <- high & people$treated == 1 &
  people$sbp < 140 & people$dbp < 90
adults <- nrow(people)
pressure <- sum(high)
under <- sum(ok)
loose <- pressure - under
here <- round(c(adults = adults, loose = loose, under = under) /
                nrow(villages))
here
```

    adults  loose  under 
       212     63      6 

``` r
kinds <- c("high, not under control", "high, under control",
           "no high blood pressure")
n <- here[["adults"]]
dots <- data.frame(x = (seq_len(n) - 1) %% 18,
  y = -((seq_len(n) - 1) %/% 18),
  kind = factor(rep(kinds, c(here[["loose"]], here[["under"]],
    n - here[["loose"]] - here[["under"]])), kinds))
ggplot(dots, aes(x, y, colour = kind, shape = kind)) +
  geom_point(size = 2.8) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981",
                                 "#8b9096")) +
  scale_shape_manual(values = c(17, 16, 1)) +
  guides(colour = guide_legend(ncol = 1),
         shape = guide_legend(ncol = 1)) +
  labs(x = NULL, y = NULL, colour = NULL, shape = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

{{% lectures/then %}}
Can one fact be said three ways, all of them true?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Who is not in the room

Look again at the triangles. In the simulated district
4,918 of the 6,699 adults with high
blood pressure have never been told that they have it. Nobody marches for an
illness they do not know about. A crash has families, photographs and a date.

Not everybody can put things on an agenda. A study from Tanzania, resting on 11
interviews with policy makers, concluded that power over the agenda often lay
with donors rather than the government.[^14] An analyst who listens only to
loud voices inherits their list. Keeping a subject off it is power too.

## While the window is shut

"So we wait for a crash?" asks the health officer. Nobody can order a window, but
you can have the answer ready when one opens.

- The problem in one sentence, with a number and a comparison.
- A few options, priced, including changing nothing.
- Honest frames, chosen before anybody is in a hurry.
- Who would push, and which dates matter, such as the budget, a report and an
  election.

Do not borrow the crash, as if strokes and buses were one case, or promise
lives nobody has counted.

"Then that [plan we unwrapped](/lectures/health-systems/policy/)," says the
health officer, "was an answer waiting for a window."

## The window is the call

The ministry rings again. The money must be assigned before the budget closes, and
blood pressure is, for once, on the list.

{{% lectures/takeaway %}}

The ministry's call is a window for blood pressure, in a simulated district where
6,079 of the 6,699 adults who have it do not have it under
control.

{{% /lectures/takeaway %}}

The health officer turns the twelve columns over and, on the back of the page,
starts on one sentence.

[^1]: Hoefer R (2022). The multiple streams framework: understanding and
    applying the problems, policies, and politics approach. *Journal of Policy
    Practice and Research*. The account of Kingdon's framework used here.
    <https://doi.org/10.1007/s42972-022-00049-2>

[^2]: Eisensee T, Strömberg D (2007). News droughts, news floods, and U.S.
    disaster relief. *Quarterly Journal of Economics*, 122(2), 693-728. Abstract
    read. <https://doi.org/10.1162/qjec.122.2.693>

[^3]: World Bank. *World Development Indicators*: under-5 mortality rate, and
    mortality from cardiovascular disease, cancer, diabetes or chronic respiratory
    disease between ages 30 and 70; external health expenditure. CC BY 4.0.
    <https://api.worldbank.org/v2/indicator/SH.DYN.NCOM.ZS>

[^4]: World Health Organization. Millennium Development Goals (MDGs), fact
    sheet, target 4.A.
    <https://www.who.int/news-room/fact-sheets/detail/millennium-development-goals-(mdgs)>

[^5]: United Nations. Sustainable Development Goal 3, target 3.4.
    <https://sdgs.un.org/goals/goal3>

[^6]: Nugent RA, Feigl AB (2010). *Where have all the donors gone? Scarce
    donor funding for non-communicable diseases*. Center for Global Development,
    Working Paper 228.
    <https://www.cgdev.org/sites/default/files/1424546_file_Nugent_Feigl_NCD_FINAL.pdf>

[^7]: Alkema L, New JR, Pedersen J, You D, and others (2014). Child mortality
    estimation 2013: an overview of updates in estimation methods. *PLoS ONE*.
    <https://doi.org/10.1371/journal.pone.0101112>

[^8]: Katikireddi SV, Hilton S, Bonell C, Bond L (2014). Understanding
    the development of minimum unit pricing of alcohol in Scotland: a qualitative
    study of the policy process. *PLoS ONE*, 9(3), e91185.
    <https://doi.org/10.1371/journal.pone.0091185>

[^9]: Office for National Statistics. Alcohol-specific deaths in the UK.
    <https://www.ons.gov.uk/peoplepopulationandcommunity/healthandsocialcare/causesofdeath/datasets/alcoholspecificdeathsintheukmaindataset>

[^10]: Robson K (12 April 2024). *The Alcohol (Minimum Pricing) (Scotland) Act
    2012 (Continuation) Order 2024*. Scottish Parliament Information Centre.
    <https://www.parliament.scot/chamber-and-committees/research-prepared-for-parliament/research-briefings/2024/4/12/2417>

[^11]: Shiffman J, Smith S (2007). Generation of political priority for
    global health initiatives: a framework and case study of maternal mortality.
    *The Lancet*, 370. <https://doi.org/10.1016/S0140-6736(07)61579-7> Read in the
    open copy of the Center for Global Development, Working Paper 129.

[^12]: Tversky A, Kahneman D (1981). The framing of decisions and the
    psychology of choice. *Science*, 211. Abstract read.
    <https://doi.org/10.1126/science.7455683>

[^13]: Akl EA, Oxman AD, Herrin J, and others (2011). Using alternative
    statistical formats for presenting risks and risk reductions. *Cochrane
    Database of Systematic Reviews*. Abstract read.
    <https://doi.org/10.1002/14651858.CD006776.pub2>

[^14]: Fischer SE, Strandberg-Larsen M (2016). Power and agenda-setting in
    Tanzanian health policy: an analysis of stakeholder perspectives.
    *International Journal of Health Policy and Management*. Abstract read.
    <https://doi.org/10.15171/ijhpm.2016.09>
