---
title: Who Pays for Year Five?
description: >-
  An invented province gets its software free, and we add up what ten years of
  running it cost and how much of that falls due after the start. We then price
  a visit and a change of supplier, and list what to write into a contract.
date: 2024-04-13T00:00:00.000Z
weight: 150
tags:
  - digital-health
  - costs
  - implementation
  - r
math: true
params:
  kind: lecture
---


We have settled [who decides](/lectures/digital-health/governance/). Now the
director arrives with good news. "The software is free."

The engineer asks to see the rest of the sheet. The doctor asks what the patient
gets for it.

So what does free software cost? Our province is invented, and so is its budget:
we made up every price, in US dollars of 2023. The list of its 120 places of care
is simulated. None of it describes a real country.

## Free, like a puppy

A friend offers you a free puppy. Then come food, a lead, the animal doctor and
a new left shoe, and they keep coming for about as long as the dog does.

Our free software is a puppy. Its **licence**, the permission to use it, costs
nothing. Somebody must still set it up and move the old records into it. Every
place needs tablets, a network, backup power and lessons. All 120 will share one
**platform**, the computers and services that every program uses, and a team has
to keep that running.

{{% lectures/table %}}
<div class="table-scroll">

| Who and when | What for | US dollars |
|:--------------------|:----------------------------------------|----------:|
| Shared, once | Setting up and adapting | 240,000 |
| Each place, once | Old records, tablets, network, power, training | 6,800 |
| Shared, every year | Machines, team, security, changes | 367,000 |
| Each place, every year | Internet, repairs, new staff, help desk | 2,010 |

</div>
<!--slot-->
The invented price list of the free software.
{{% /lectures/table %}}

Before adding it all up, we try a small piece by hand.

{{% lectures/walkthrough id="1" %}}
What do five places cost over three years?
<!--slot-->

1.  Paid once: the shared setting up, and five times the price of a place.

    240,000 + 5 × 6,800 = 274,000

2.  Paid every year: the shared costs, and five places again.

    367,000 + 5 × 2,010 = 377,050

3.  Three years of running come on top of the start.

    274,000 + 3 × 377,050 = 1,405,150

4.  Take away the start to see what was still to come.

    1,405,150 - 274,000 = 1,131,150

{{% lectures/result %}}

Five places for three years cost US\$ 1,405,150, and
81% of it falls due after the
start.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$T = S + n \times Y$$

\(T\) is the total, \(S\) what is paid once, \(Y\) what is paid each year and
\(n\) the number of years.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
part <- function(when, per)
  sum(costs$amount[costs$when == when & costs$per == per])
bill <- function(places, years) {
  once <- part("start", "platform") +
    places * part("start", "facility")
  yearly <- part("year", "platform") +
    places * part("year", "facility")
  c(once = once, yearly = yearly, total = once + years * yearly)
}
five <- bill(5, 3)
five
```

       once  yearly   total 
     274000  377050 1405150 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The start felt like the big cheque, yet it is smaller than a single year of
running. Now for the whole province, and for longer.

{{% lectures/code %}}

``` r
costs <- read.csv("../files/costs.csv")
places <- 120
# A price "per facility" is paid by each place, others only once.
times <- ifelse(costs$per == "facility", places, 1)
costs$total <- costs$amount * times
aggregate(total ~ when + per, data = costs, FUN = sum)
```

       when      per  total
    1 start facility 816000
    2  year facility 241200
    3 start platform 240000
    4  year platform 367000

{{% lectures/then %}}
What do five places cost over three years?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Ten years on one sheet

The sum of everything a thing costs over its life, buying, running, mending and
all, is its **total cost of ownership**. We take the start and then ten full
years, with all 120 places in from the first of them.

<figure id="fig-years">
<img src="figures/fig-years-1.svg" alt="Stacked bars from the start to year ten. The start alone is about one million US dollars. Each year of running adds about 0.6 million on top, so that year five stands at about 4.1 million and year ten at about 7.1 million." loading="lazy">
<figcaption>Figure 1: All money spent by the end of each year, in the invented budget for 120 simulated places. The brown start stays the same while the green part grows.</figcaption>
</figure>

In <a href="#fig-years" class="quarto-xref">Figure 1</a> the short first bar is the start, US\$ 1,056,000. Each year
adds US\$ 608,200: US\$ 4.1 million spent by the
end of year five, and US\$ 7.1 million by the end of year ten.

{{% lectures/keynumber %}}
85%
<!--slot-->

of the ten-year bill falls due after the start, in this invented budget for the
free software.

{{% /lectures/keynumber %}}

The sum takes every dollar at face value. It adds nothing for prices that rise,
and it does not **discount**, which means counting later money for less.
[What Does It Cost?](/lectures/health-economics/costs/) explains both.

{{% lectures/deeper %}}
If prices rise, or later money counts for less
<!--slot-->

Two common changes pull in opposite directions. We try each on the yearly
amount. Discounting starts with the first year of running, price rises with the
second.

{{% lectures/table %}}
<div class="table-scroll">

| The yearly amount       | Ten-year total | Share after the start |
|:------------------------|---------------:|----------------------:|
| As it is                |    7.1 million |                   85% |
| Discounted at 3% a year |    6.2 million |                   83% |
| Rising by 5% a year     |    8.7 million |                   88% |

</div>
<!--slot-->
Both rates are our choice, to show the direction and rough size.
{{% /lectures/table %}}

Discounting takes 0.9 million off, and rising prices
put 1.6 million on. The lesson stays where it was.

{{% lectures/code %}}

``` r
y <- 1:10
discounted <- once + sum(yearly / 1.03^y)    # 3% a year
rising <- once + sum(yearly * 1.05^(y - 1))  # prices up 5% a year
round(c(plain = total, discounted = discounted, rising = rising))
```

         plain discounted     rising 
       7138000    6244069    8705874 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Our sheet also leaves things out. It has no line for travel, for
finding out whether the thing helps, or for hours away from patients. A study of
26 primary care practices in north Texas, published in 2011, did count hours. It
estimated that putting in an electronic record cost an average five-doctor
practice US\$ 162,000, with US\$ 85,500 of upkeep in the first year. Staff needed
134 hours per doctor to get ready to use it.[^1] Those are American prices,
and no guide to ours.

The World Health Organization's guide to planning digital health says that full
costs are often underestimated, because budgets attend to the first trial or
rollout and forget the long running afterwards.[^2]

{{% lectures/code %}}

``` r
ten <- bill(120, 10)
ten
```

       once  yearly   total 
    1056000  608200 7138000 

``` r
once <- ten[["once"]]
yearly <- ten[["yearly"]]
total <- ten[["total"]]
after <- (total - once) / total    # share that falls due later
```

``` r
library(ggplot2)
years <- 0:10
spent <- rbind(
  data.frame(year = years, money = once, kind = "Start"),
  data.frame(year = years, money = years * yearly,
             kind = "Running"))
spent$kind <- factor(spent$kind, c("Running", "Start"))
ggplot(spent, aes(year, money / 1e6, fill = kind)) +
  geom_col(width = 0.75) +
  annotate("text", x = 0, y = 6.9, hjust = 0,
           label = "Green: running", colour = "#0f7981") +
  annotate("text", x = 0, y = 6.0, hjust = 0,
           label = "Brown: the start", colour = "#8a4b00") +
  annotate("text", x = c(5, 10),
           y = (once + c(5, 10) * yearly) / 1e6 + 0.35,
           label = sprintf("%.1f",
                           (once + c(5, 10) * yearly) / 1e6)) +
  scale_fill_manual(values = c(Running = "#0f7981",
                               Start = "#8a4b00")) +
  scale_x_continuous(breaks = years) +
  labs(x = "Years of running", y = "Million US$ spent so far") +
  theme(legend.position = "none")
```

{{% lectures/then %}}
If prices rise, or later money counts for less
{{% /lectures/then %}}
{{% /lectures/code %}}

## The donor goes home

Our donor, also invented, offers to pay the whole
start, and there will be a ribbon to cut.

The gift is US\$ 1,056,000. It leaves behind US\$ 6,082,000 over
ten years, 5.8 times the size of the gift, for
somebody who may not have been at the ribbon. Year five costs the same
US\$ 608,200 as year one. If no budget has a line for it, the internet
bill goes unpaid, a tablet breaks and stays broken, and the paper book comes
back out of the drawer.

Of the 40 programs in the province's envelope, invented
like the rest, 17 have money that ends in
2024 or earlier, as [Who Decides?](/lectures/digital-health/governance/) found.

{{% lectures/takeaway %}}

Before accepting a start, write down who pays each year after it, and from which
budget. A donor can help to answer that, if asked early.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
apps <- read.csv("../files/apps.csv")
sum(apps$until <= 2024, na.rm = TRUE)
```

    [1] 17

{{% /lectures/code %}}

## Small change, for each visit

Millions mean little at a desk, so we share the bill out. Per place it is US\$ 59,483 over ten years. Per visit
it needs one more number.

{{% lectures/walkthrough id="2" %}}
What does the system add to one visit?
<!--slot-->

1.  Add up the visits a day at the 120 simulated places.

    9,349 visits a day

2.  We assume 300 open days a year, for ten years.

    9,349 × 300 × 10 = 28,047,000

3.  Share the ten-year bill among those visits.

    7,138,000 / 28,047,000 = 0.25

{{% lectures/result %}}

The system adds about 25 US cents to a visit, if
visits stay as they are and every one of them goes through it.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
facilities <- read.csv("../files/facilities.csv")
per_day <- sum(facilities$visits)
days <- 300                  # open days a year: our assumption
all_visits <- per_day * days * 10
c(a_day = per_day, ten_years = all_visits,
  each = total / all_visits)
```

           a_day    ten_years         each 
    9.349000e+03 2.804700e+07 2.545014e-01 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Whether so little is money well spent depends on what
patients get in return, as in
[Is It Worth It?](/lectures/health-economics/comparison/). Whether the money can be
found in each year is another question, called **budget impact**, in
[Worth It, but Can We Pay?](/lectures/health-economics/budget/).

The average also hides the small places. A place's own costs are the same on our
sheet whether it sees ten patients a day or six hundred.

{{% lectures/deeper %}}
A small clinic and a big hospital
<!--slot-->

Here we count only what each place pays for itself, US\$ 26,900 over ten
years, and leave the shared costs out.

{{% lectures/table %}}
<div class="table-scroll">

| Kind of place | Visits a day | US cents a visit |
|:--------------|-------------:|-----------------:|
| Clinic        |           22 |               40 |
| Health centre |           68 |               13 |
| Hospital      |          290 |                3 |

</div>
<!--slot-->
Own costs per visit, middle place of each kind (simulated).
{{% /lectures/table %}}

The clinic pays most for each visit. The hospital's figure is too kind, though:
we gave it the same tablets, training and repairs as a clinic, which no real
budget would. Price a place by its size before using a table like this.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
own <- part("start", "facility") + 10 * part("year", "facility")
facilities$own_cost <- own / (facilities$visits * days * 10)
by_kind <- aggregate(cbind(visits, own_cost) ~ kind,
                     data = facilities, FUN = median)
by_kind
```

               kind visits   own_cost
    1        clinic   22.5 0.39871542
    2 health centre   68.5 0.13096304
    3      hospital  290.5 0.03118794

{{% /lectures/code %}}

## Which guess matters

Every price here is our guess. A real planner guesses too, with more care. So we
change one thing at a time and see how far the total moves.

<figure id="fig-guesses">
<img src="figures/fig-guesses-1.svg" alt="Dot plot of the total in million US dollars. As planned 7.1. Equipping places a quarter dearer 7.3. A licence of 500 dollars 7.7. Places' yearly costs a quarter higher 7.7. Shared yearly costs a quarter higher 8.1. Only 60 places 5.5. Five years instead of ten 4.1." loading="lazy">
<figcaption>Figure 2: The ten-year bill with one guess changed at a time (dashed: as planned). Invented prices, simulated places.</figcaption>
</figure>

In <a href="#fig-guesses" class="quarto-xref">Figure 2</a> the longest lines belong to choices about what we count: how many
years, and how many places. Among the prices, those that return every year
matter most. Equipping every place for a quarter more adds less than a licence of
US\$ 500 a place a year, which we invented to see what "not free" would do.

Halving the places saves only
23% of the bill. The shared team and
machines cost the same for 60 places as for 120.

{{% lectures/code %}}

``` r
what_if <- function(start_place = 1, shared = 1, each = 1,
                    licence = 0, places = 120, years = 10) {
  once <- part("start", "platform") +
    start_place * places * part("start", "facility")
  yearly <- shared * part("year", "platform") +
    places * (each * part("year", "facility") + licence)
  once + years * yearly
}
guesses <- c(
  "As planned" = what_if(),
  "Equipping places\ncosts 25% more" =
    what_if(start_place = 1.25),
  "A licence at US$ 500\na place a year" = what_if(licence = 500),
  "Each place's yearly\ncosts 25% more" = what_if(each = 1.25),
  "Shared yearly\ncosts 25% more" = what_if(shared = 1.25),
  "Only 60 places" = what_if(places = 60),
  "Count five years,\nnot ten" = what_if(years = 5))
round(guesses)
```

                              As planned     Equipping places\ncosts 25% more 
                                 7138000                              7342000 
    A licence at US$ 500\na place a year  Each place's yearly\ncosts 25% more 
                                 7738000                              7741000 
           Shared yearly\ncosts 25% more                       Only 60 places 
                                 8055500                              5524000 
              Count five years,\nnot ten 
                                 4097000 

``` r
change <- data.frame(guess = names(guesses),
                     total = guesses / 1e6)
change$guess <- factor(change$guess, rev(change$guess))
ggplot(change, aes(total, guess)) +
  geom_vline(xintercept = total / 1e6, linetype = "dashed") +
  geom_segment(aes(xend = total[1], yend = guess),
               colour = "#0f7981", linewidth = 1) +
  geom_point(size = 3) +
  geom_text(aes(label = sprintf("%.1f", total),
                hjust = ifelse(total < total[1], 1.4, -0.4))) +
  scale_x_continuous(limits = c(2.8, 9.2)) +
  labs(x = "Ten-year total, million US$", y = NULL)
```

{{% /lectures/code %}}

## Build it, buy it or share it

"Why not write our own?" says the director, who has a nephew.

Compare the three broad ways by two questions that a price does not answer: who
does the work, and who can leave?

{{% lectures/table %}}
<div class="table-scroll">

| Way | Who does the work | What makes leaving hard |
|:-----------------------|:-----------------------|:-----------------------|
| Build it | Our own programmers | Only one of them understands it |
| Buy it | A supplier, under contract | Our records and habits sit inside its product |
| Share it | A community, and whoever we hire | Somebody must be able to read the code |

</div>
<!--slot-->
Three ways, and the trap in each.
{{% /lectures/table %}}

The third way is **open source**: the **source code**, the text that programmers
write, is public, and a licence lets anybody use and change it. The free software
movement puts it as free in the sense of free speech, not of free
beer.[^3] A program can cost nothing to license, as ours does, and still have
to be fed.

Sharing can help: twenty provinces need not invent one program twenty times. Ask
whether there is a live community that mends faults, and who
here can make the changes we need. Volunteers do not take night calls because we
would like them to.

Some shared tools are recognised as **digital public goods**: roughly, open
software, standards, data, content or artificial intelligence systems that
respect privacy and law, do no harm and serve the United Nations' goals for development.[^4] The label describes a
product. It says nothing about your bill.

{{% lectures/deeper %}}
What a digital public good has to show
<!--slot-->

The Digital Public Goods Alliance keeps a standard with nine tests, among them an
open licence, a clear owner, documentation that lets a technical stranger run the
software, and protection of privacy.[^5]

Read the sixth with care. It asks that data which do not identify a person can be
taken out in a form that no single firm owns. A patient's record identifies a
person. The Alliance also says that it judges the design of the product, not how
anybody has installed it.

So the label is a good first filter, and no substitute for trying to get your own
records out.

{{% /lectures/deeper %}}

## The door out has a price

Picture the day you move out of a house, with
the wardrobe that was built in the bedroom and is wider than the door.

When leaving a supplier or a program costs so much that we stay though we would
rather not, we are in **lock-in**. It can happen with all three ways. The useful
move is to price the leaving before arriving. Suppose that in year five another
system is offered, and it would cost US\$ 50,000 a year less to run.

{{% lectures/walkthrough id="3" %}}
What would it cost to change in year five?
<!--slot-->

1.  Set up and adapt the new system, at the price of the first time.

    240,000

2.  Move the records and train the staff, at 120 places.

    108,000 + 132,000 = 240,000

3.  Run old and new side by side for six months, so that half a year of running
    is paid twice. This is our assumption.

    608,200 / 2 = 304,100

4.  Add up, and see how long the saving takes to repay it.

    240,000 + 240,000 + 304,100 = 784,100

    784,100 / 50,000 = 15.7 years

{{% lectures/result %}}

Leaving costs about US\$ 784,100, and a saving of US\$ 50,000 a year
needs 16 years to repay it. We would stay.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
price <- function(item) costs$total[costs$item == item]
move <- c(
  setup = price("Setting it up and adapting it"),
  records = price("Moving the old records"),
  training = price("First training"),
  both = yearly / 2)          # six months with both running
c(move, total = sum(move), years = sum(move) / 50000)
```

         setup    records   training       both      total      years 
    240000.000 108000.000 132000.000 304100.000 784100.000     15.682 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That is the friendly case, in which the records come out whole and readable. A
supplier who can do this sum knows how far its charges may rise before we go.

## Write it down before you sign

We are not lawyers, and this is a list to take to one. Each line is cheaper to
settle before signing than after.

{{% lectures/table %}}
<div class="table-scroll">

| In the contract | The question it answers |
|:-----------------------------------|:-----------------------------------|
| Data out, whole, in a standard form | Can we leave with our records, when, and at what price? |
| The code held by a third party | What if the supplier closes? |
| Service | What counts as down, and who measures? |
| Price of changes | What does a new report or rule cost next year? |
| The end | How much notice, and who helps us move? |
| Ownership | Whose are the data, the changes and the manuals? |

</div>
<!--slot-->
Six things to have in writing.
{{% /lectures/table %}}

A standard form means one that another system can read, such as
[FHIR resources](/lectures/interoperability/resources/) (Fast Healthcare
Interoperability Resources). Ask to see it done with
a sample before signing. Code held by a third party, to be handed over if the
supplier fails, is called **escrow**. It helps only if somebody can then build
and run it. What to say about service is in
[Ninety-Nine Per Cent](/lectures/digital-health/reliability/).

Read slowly, too, any clause about who is to blame. In 2009 Koppel and Kreda
wrote in an American medical journal about **hold harmless** clauses, which spare
a supplier the liability when a failure of its system harms a
patient.[^6] A task force of the American Medical Informatics Association
reported that some contracts made the buyer cover claims even for harm it had not
caused, and that some stopped buyers telling others about faults. It advised
that neither side should be excused from its own faults, and that users must stay
free to report hazards.[^7] Both speak of the United States some years ago.
The law where you work may differ.

## What we can tell the director

"So it is not free," says the director.

Only the licence is. In our invented province the start costs
US\$ 1.1 million and ten years cost about
US\$ 7.1 million, some 25 cents a
visit. We cannot say from this whether it is worth it. We can say what to ask on
Monday. Who pays year five? Could we get our
records out this afternoon? Who mends it, and what do they charge?

The director turns to this year's budget and counts for a while. "We can pay for
five places."

We have 120. Five places alone would cost US\$ 4.0
million over ten years, more than half of the whole, because five must carry the
same team as 120. Still, five is where many begin. Next,
[The Pilot That Never Grew Up](/lectures/digital-health/scale/).

[^1]: Fleming NS, Culler SD, McCorkle R, Becker ER, Ballard DJ (2011). The
    financial and nonfinancial costs of implementing electronic health records
    in primary care practices. *Health Affairs*. Figures from the abstract.
    <https://doi.org/10.1377/hlthaff.2010.0768>

[^2]: World Health Organization (2020). *Digital implementation investment
    guide: integrating digital interventions into health programmes*, chapter 7.
    <https://www.who.int/publications/i/item/9789240010567>

[^3]: Free Software Foundation. What is free software?
    <https://www.gnu.org/philosophy/free-sw.en.html>. The foundation speaks of
    free software; open source is a neighbouring term with its own history.

[^4]: Digital Public Goods Alliance. Digital public goods, after the United
    Nations Secretary-General's Roadmap for Digital Cooperation.
    <https://www.digitalpublicgoods.net/digital-public-goods>

[^5]: Digital Public Goods Alliance. Digital Public Goods Standard,
    version 1.1.4. <https://github.com/DPGAlliance/DPG-Standard> and
    <https://www.digitalpublicgoods.net/standard>

[^6]: Koppel R, Kreda D (2009). Health care information technology vendors'
    "hold harmless" clause: implications for patients and clinicians. *JAMA*.
    <https://doi.org/10.1001/jama.2009.398>. Described here from the summary of
    the US Agency for Healthcare Research and Quality:
    <https://psnet.ahrq.gov/issue/health-care-information-technology-vendors-hold-harmless-clause-implications-patients-and>

[^7]: Goodman KW, Berner ES, Dente MA, et al. (2011). Challenges in ethics,
    safety, best practices, and oversight regarding HIT vendors, their customers,
    and patients: a report of an AMIA special task force. *Journal of the
    American Medical Informatics Association*.
    <https://doi.org/10.1136/jamia.2010.008946>
