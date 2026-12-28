---
title: What Does It Cost?
description: >-
  The doctor says four dollars a session. The director asks four dollars to
  whom, when, and if how many turn up. We add up a simulated trial, move money
  between years and countries, and find that the average hides most patients.
date: 2024-08-03T00:00:00.000Z
weight: 50
tags:
  - health-economics
  - r
math: true
aliases:
  - /lectures/health-econ/costs/
  - /lectures/health-econ/costs/slide/
params:
  kind: lecture
---


"Four dollars a session," says the doctor, as though that settles it.

You look after the numbers at a heart clinic. The doctor's page asks for supervised
exercise for every heart patient, and it lies on the desk of the director, who holds
the budget ([Nothing Is Free](/lectures/health-economics/scarcity/)). The director
waits for more, and there is no more.

"Four dollars to whom?" says the director at last. "Four dollars if how many turn
up? And what else happens to a patient on your programme that I end up paying for?"

The doctor looks at you.

## Multiply and hope

The quickest answer is to count the sessions and multiply by four. The clinic has
never run a trial of the programme, so we rehearse one on the computer with our
patients' ages, sexes and diagnoses. They come from the folder of 303 rows and 302
heart patients, examined at the Cleveland Clinic in the 1980s.[^1] In this
simulated trial half are offered the exercise programme and half get usual care, the
care they would have had anyway. We count one year, and nothing in it can show
whether exercise works.

The 151 patients offered the programme went to
70 sessions each, on average. At four dollars a
session that is about US\$ 278 a patient, in US
dollars of 2022.

"And without the programme," says the director, "these people would have cost me
nothing?"

They would not. Some would have turned up without an appointment anyway, or spent
nights in hospital, and a programme can change that too. The director is asking for
the *difference* between two futures. So we need everything that might differ, and a
decision about whose money we count.

{{% lectures/code %}}

``` r
trial <- read.csv("../../data/trial.csv", na.strings = "",
  colClasses = c(eq_0 = "character", eq_6 = "character",
                 eq_12 = "character")) # simulated
programme <- subset(trial, arm == "programme")
c(patients = nrow(programme), sessions = mean(programme$sessions),
  dollars = mean(4 * programme$sessions))
```

     patients  sessions   dollars 
    151.00000  69.57616 278.30464 

{{% /lectures/code %}}

## Decide whose money it is

A **cost** is the value of something used up. Picture three people keeping accounts
for the same patient. The **payer**, such as a national insurance or a clinic, writes
down what it pays. The **patient** writes down what leaves their own pocket and day.
The third writes for **society**: everything used up, whoever pays. Where you stand
to count is your **perspective**.

{{% lectures/table %}}
<div class="table-scroll">

| What happens                 | Payer     | Patient             | Society       |
|:-----------------------------|:----------|:--------------------|:--------------|
| A supervised session         | pays      | nothing, if covered | counts        |
| A visit or night in hospital | pays      | pays any share      | counts        |
| The fare to the clinic       | not seen  | pays                | counts        |
| Time on travel and exercise  | not seen  | gives it up         | counts        |
| Paid work missed when ill    | not seen  | may lose pay        | counts        |
| A fee for a session          | pays less | pays                | nothing extra |

</div>
<!--slot-->
The same events, three sets of books.
{{% /lectures/table %}}

A fee, in the last line, is easy to count twice. It only moves money from one hand
to another, which is called a **transfer**. It uses up no room, nurse or hour, so
society does not count it again.

So one programme can have three costs that are all correct, and a report has to say
which one it gives. The director asks what comes out of the budget, so our main analysis,
the **base case**, takes the payer's view. That is our choice.
Indonesia's guideline asks for society's view in the main analysis,[^2] one
reason to show the wider view as well.[^3]

## Count it, then price it

Costing is like writing out the receipt after the shopping. You **identify** what was
used, **measure** how much for each patient, and **value** each item at the price of
one, its **unit cost**.[^4]

A session costs US\$ 4, a visit without an appointment
US\$ 15 and a night in hospital US\$ 60. These are
**invented prices**, marked *illustrative* in the file, so do not quote them to
anybody. Real prices come from tariffs, accounts or a stopwatch, and they are often
where the argument is.

At those prices one simulated patient, with 73 sessions,
1 visit and 3 nights in hospital, cost US\$ 487.
For 50 of the 302 patients this sum cannot be done,
because answers about visits and nights never came back. We leave them out, which is
fine for learning to count and risky for deciding anything.
[The Trial with a Price Tag](/lectures/health-economics/trial/) deals with them.

{{% lectures/walkthrough id="1" %}}
How much more did a patient on the programme cost?
<!--slot-->

1.  Price the average use on the programme, in US\$: sessions, visits, nights.

    278.3 + 30.9 +
    120.5 = 429.7

2.  Do the same for usual care, which has no sessions.

    40.3 + 136.9 =
    177.2

3.  Take the second total from the first.

    429.7 − 177.2 =
    252.5

{{% lectures/result %}}

Among patients with known costs, one on the programme cost the payer US\$
252.50 more in the first year, on average, than one in usual care.

{{% /lectures/result %}}
{{% lectures/formula %}}

The cost of patient \(i\) is every quantity times its unit cost, added up:

$$C_i = \sum_{j} q_{ij} \, c_j$$

\(q_{ij}\) is how much of resource \(j\) patient \(i\) used, and \(c_j\) is what one
unit of it costs. The interval below is that of Welch's t test.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
known <- subset(trial, !is.na(cost))
used <- aggregate(cbind(sessions, visits, nights, cost) ~ arm,
                  data = known, FUN = mean)
cbind(arm = used$arm, round(used[-1], 1))
```

            arm sessions visits nights  cost
    1 programme     69.6    2.1    2.0 429.7
    2     usual      0.0    2.7    2.3 177.2

``` r
means <- tapply(known$cost, known$arm, mean)
extra <- means[["programme"]] - means[["usual"]]
extra
```

    [1] 252.501

``` r
round(t.test(cost ~ arm, data = known)$conf.int[1:2])
```

    [1] 148 357

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

In the simulated trial, plausible values for the extra cost run from
US\$ 148 to 357 (a 95% confidence interval). The method assumes
that over many such trials this difference would scatter in a bell shape. With costs
this lopsided, [the trial chapter](/lectures/health-economics/trial/) looks again.

<figure id="fig-parts">
<img src="figures/fig-parts-1.svg" alt="Two panels of horizontal bars, one above the other. With the exercise programme, sessions cost about 278 dollars, nights in hospital about 120 and clinic visits about 31. With usual care there are no sessions, nights cost about 137 and visits about 40." loading="lazy">
<figcaption>Figure 1: The sessions drive the extra cost. Average first-year cost per patient, simulated trial, invented prices.</figcaption>
</figure>

In <a href="#fig-parts" class="quarto-xref">Figure 1</a> the sessions make the whole difference and a little more. The
programme group spends less on visits and nights only because we built the simulation
that way, so that is no finding.

{{% lectures/takeaway %}}

At invented prices the programme's sessions cost about US\$
278 a patient in the first year, more than the whole extra
cost of US\$ 253.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
prices <- read.csv("../../data/unit-costs.csv")
prices[prices$source == "illustrative", c("item", "usd")]
```

          item usd
    1  session   4
    2    visit  15
    3    night  60
    4 day_lost  10

``` r
trial$cost <- with(trial, 4 * sessions + 15 * visits +
                            60 * nights)
table(trial$arm, is.na(trial$cost),
      dnn = c("arm", "cost missing"))
```

               cost missing
    arm         FALSE TRUE
      programme   128   23
      usual       124   27

{{% lectures/then %}}
How much more did a patient on the programme cost?
{{% /lectures/then %}}

``` r
library(ggplot2)
parts <- data.frame(
  arm = rep(used$arm, 3),
  what = factor(rep(c("Sessions", "Clinic visits",
                      "Hospital nights"), each = 2),
                c("Clinic visits", "Hospital nights", "Sessions")),
  usd = c(4 * used$sessions, 15 * used$visits, 60 * used$nights))
groups <- as_labeller(c(programme = "Exercise programme",
                        usual = "Usual care"))
ggplot(parts, aes(usd, what, fill = arm)) +
  geom_col(width = 0.65, colour = NA) +
  geom_text(aes(label = round(usd)), hjust = -0.2) +
  facet_wrap(~arm, ncol = 1, labeller = groups) +
  scale_fill_manual(values = c("#0f7981", "#8a4b00")) +
  expand_limits(x = 320) +
  labs(x = "Average cost per patient (US$)", y = NULL) +
  theme(legend.position = "none",
        panel.grid.major.y = element_blank())
```

{{% /lectures/code %}}

## Add the days of work

The trial also asked how many days of paid work each patient lost. That loss is a
**productivity cost** (or indirect cost), unlike the **direct** cost of care. We
price a day at US\$ 10, again invented.

The extra cost goes from US\$ 252.50 to
US\$ 246.47. Both groups cost more, and the
difference hardly moves.

The view seems to make no difference, but look at why. In these invented data nobody
aged 60 or older loses a paid day, so this way of counting gives their time no value
at all. That is an ethical choice, although it looks like arithmetic.

There is also what nobody recorded. A patient on the programme went to about
70 sessions, and nobody wrote down the
fares or the hours. Suppose that each session cost the patient one dollar, fare and
time together. Society's extra cost would rise by about
US\$ 70, and each further dollar a
session would add as much again.

{{% lectures/code %}}

``` r
known$societal <- known$cost + 10 * known$days_lost
wide <- tapply(known$societal, known$arm, mean)
round(c(wide, extra = wide[["programme"]] - wide[["usual"]]), 2)
```

    programme     usual     extra 
       474.09    227.62    246.47 

{{% /lectures/code %}}

## Count who else is in the room

The director also asked how many turn up. A room and a physiotherapist cost the
same whether five come or fifty, as a taxi does however many share it. That is a
**fixed** cost. One that grows with each patient, such as materials, is **variable**.

For this section only we invent new numbers: US\$ 60 a session for room and
physiotherapist, US\$ 1 of materials a patient, and space for 50.

{{% lectures/walkthrough id="2" %}}
What does one session cost for each patient who comes?
<!--slot-->

1.  Suppose 20 come. Add the materials to the room.

    60 + 20 × 1 = 80

2.  Share the total among the 20.

    80 / 20 = 4

3.  Now suppose only 5 come.

    (60 + 5 × 1) / 5 = 13

{{% lectures/result %}}

US\$ 4 a head with 20 in the room, and
US\$ 13 with 5.

{{% /lectures/result %}}
{{% lectures/formula %}}

With \(F\) for the fixed cost, \(v\) for the variable cost of one patient and \(n\)
patients:

$$\text{total} = F + vn$$

$$\text{average} = \frac{F}{n} + v$$

$$\text{marginal} = v$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
n <- c(5, 10, 20, 50)
room <- 60 # per session, however many come (invented)
each <- 1  # per patient who comes (invented)
data.frame(patients = n, total = room + each * n,
           average = room / n + each, marginal = each)
```

      patients total average marginal
    1        5    65    13.0        1
    2       10    70     7.0        1
    3       20    80     4.0        1
    4       50   110     2.2        1

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

So four dollars is true only when 20 people are in the session. The
total shared out per head is the **average cost**. What one more patient adds is the
**marginal cost**, here always US\$ 1.

<figure id="fig-group">
<img src="figures/fig-group-1.svg" alt="A falling curve of average cost per patient, from 13 dollars with 5 patients through 4 dollars with 20 to 2.20 with 50. A flat dashed line for marginal cost stays at 1 dollar." loading="lazy">
<figcaption>Figure 2: The cost per head falls as the room fills. One more patient always adds US$ 1. Invented numbers.</figcaption>
</figure>

Which number the director needs depends on the decision. To fill an empty place in a
session that meets anyway, take the marginal cost. To start a new one, take the whole
cost, room included. Patient number 51 is very expensive, because that patient needs
a second room. An empty room also has a price if something else could use it, as
[Nothing Is Free](/lectures/health-economics/scarcity/) shows.

{{% lectures/code %}}

``` r
size <- data.frame(patients = 5:50)
size$average <- room / size$patients + each
ggplot(size, aes(patients, average)) +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_hline(yintercept = each, colour = "#8a4b00",
             linetype = "dashed", linewidth = 1) +
  annotate("point", x = 20, y = 4, size = 3, colour = "#161c26") +
  annotate("text", x = 20, y = 5.2, hjust = 0,
           label = "20 patients: US$ 4") +
  annotate("text", x = 50, y = 3.3, hjust = 1,
           label = "average", colour = "#0f7981") +
  annotate("text", x = 50, y = 0, hjust = 1,
           label = "one more patient", colour = "#8a4b00") +
  scale_y_continuous(limits = c(-0.4, 13)) +
  labs(x = "Patients in the session", y = "US$ per patient")
```

{{% /lectures/code %}}

## A dollar of which year, in which country?

Prices often come from older studies, and a general rise in prices, **inflation**,
makes them too low for today. Suppose a report puts a course of rehabilitation at
Rp 10 million in 2018, an amount we invent.

Raise the price first and then change the currency, and it is about
US\$ 748 of 2022. Do it in the other order and it is
US\$ 819. Report which order you used.

{{% lectures/deeper %}}
An old price in new money
<!--slot-->

A **consumer price index** (CPI) follows the price of a fixed basket of what
households buy. To move an amount from one year to another, multiply by the ratio of
the two indices. These indices and exchange rates are real, from the World
Bank.[^5]

<div class="table-scroll">

| Year | Price index, Indonesia | Price index, United States | Rupiah for US\$ 1 |
|-----------------:|-----------------:|-----------------:|-----------------:|
| 2018 |                  146.7 |                      115.2 |            14,237 |
| 2022 |                  163.1 |                      134.2 |            14,850 |

</div>

There are two roads from rupiah of 2018 to dollars of 2022.

- **Inflate, then convert.** Raise the price with Indonesia's index, then change it at
  the rate of 2022: US\$ 748.
- **Convert, then inflate.** Change it at the rate of 2018, then raise it with the
  index of the United States: US\$ 819.

Neither is a slip in arithmetic. They assume different things about which prices move
the cost. Best is to treat what is local and what is traded across borders
separately. When that cannot be done, a review of the methods recommends the first
road if most of what is used is local, such as staff and rooms, and the second if
most of it is traded, such as imported drugs and equipment.[^6] Exercise
sessions are mostly people and rooms, so we take the first. A CPI is also about
household shopping, not hospital care, so treat the result as an estimate.

{{% /lectures/deeper %}}

An Indonesian study of stronger cholesterol drugs
reports a cost of Rp 31.8 million, in money of 2022, for each year of good health
gained.[^7]

At the **market exchange rate**, what a bank uses, that is about
US\$ 2,144. Counted by what it buys at home, a rate called
**purchasing power parity** (PPP), it is Int\$ (PPP) 6,474. These
are **international dollars**, each of which buys in Indonesia about what one US
dollar buys in the United States.

{{% lectures/deeper %}}
Which rate, and what for?
<!--slot-->

The study was of people who had been in hospital with a heart attack or a threatened
one. [How Much Is a Better Year?](/lectures/health-economics/outcomes/) explains its
"year of good health". Here it is simply an amount in rupiah.

**Purchasing power parity** (PPP) is the rate at which the same basket of goods and
services costs the same in both countries.

<div class="table-scroll">

| Rate of 2022 | Rupiah for one |        The amount |
|:-------------|---------------:|------------------:|
| Market       |         14,850 |        US\$ 2,144 |
| PPP          |          4,919 | Int\$ (PPP) 6,474 |

</div>

The second figure is about 3 times the first, and both are
right, because they answer different questions.

- **Market rate:** how many dollars is this? Use it to pay for imports, or to set it
  beside other costs in US dollars, such as those of our trial.
- **PPP:** how much would this money buy at home? Use it to compare how heavy a cost
  is in different countries.

PPP prices a basket from the whole economy, so it is no price list for hospitals.
This course turns rupiah into US dollars at the market rate, and labels every amount
adjusted for purchasing power as Int\$ (PPP).

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
spending <- read.csv("../../data/spending.csv")
idn <- subset(spending, code == "IDN" & year %in% c(2018, 2022))
usa <- subset(spending, code == "USA" & year %in% c(2018, 2022))
data.frame(year = idn$year, cpi = idn$cpi, rate = idn$rate,
           us_cpi = usa$cpi)
```

      year    cpi    rate  us_cpi
    1 2018 146.73 14236.9 115.157
    2 2022 163.07 14849.9 134.211

``` r
old <- 1e7 # rupiah of 2018, an invented amount
inflate_first <- old * idn$cpi[2] / idn$cpi[1] / idn$rate[2]
convert_first <- old / idn$rate[1] * usa$cpi[2] / usa$cpi[1]
round(c(inflate_first = inflate_first,
        convert_first = convert_first))
```

    inflate_first convert_first 
              748           819 

``` r
amount <- 31843493 # rupiah of 2022
now <- subset(spending, code == "IDN" & year == 2022)
round(c(market = now$rate, PPP = now$ppp))
```

    market    PPP 
     14850   4919 

``` r
round(c(US_dollars = amount / now$rate,
        Int_dollars_PPP = amount / now$ppp))
```

         US_dollars Int_dollars_PPP 
               2144            6474 

{{% /lectures/code %}}

## Money later is worth less

A programme that protects hearts, if it does, would pay off for years. Would you
rather have US\$ 100 today, or in 20 years at unchanged prices? Take it today. Money
can be put to work meanwhile, people like good things sooner, and we may well be
richer later. So we make future amounts smaller, which is called **discounting**. It
is a separate step from correcting for inflation.

Indonesia's guideline of 2017 asked for a **discount rate** of 3% a year, and the
revision of 2022 kept it.[^8] At that rate, US\$ 100 due in 20 years counts as
about US\$ 55 today.

<figure id="fig-discount">
<img src="figures/fig-discount-1.svg" alt="Three lines start at 100. At 0 per cent the line stays at 100. At 3 per cent it falls to about 31 after 40 years, and at 5 per cent to about 14." loading="lazy">
<figcaption>Figure 3: The higher the discount rate, the less a distant US$ 100 counts today.</figcaption>
</figure>

Our first year needs no discounting. The model in later chapters does. Whether a
future year of health should shrink like money is still argued about.

{{% lectures/deeper %}}
The sum behind it, and health in the future
<!--slot-->

An amount one year away is divided by 1.03:

100 / 1.03 = 97.1

An amount 20 years away is divided by 1.03 twenty times over:

100 / 1.03<sup>20</sup> = 55.4

An amount \(C\) that falls \(t\) years from now has this **present value** at a
discount rate \(r\) a year:

$$PV = \frac{C}{(1 + r)^t}$$

The arithmetic of discounting looks like that of inflation, but the reason differs.

Should a year of health in the future shrink in the same way? The Indonesian
guideline says yes. Others argue for a lower rate for health, for instance because
people may value health more as they grow richer, and in 2018 the national guidelines
of Belgium, the Netherlands, Poland and Russia recommended different
rates.[^9] The question is open, and it matters for prevention, which spends now
and gains later.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
present <- function(amount, years, rate) {
  amount / (1 + rate)^years
}
round(present(100, c(1, 10, 20, 40), 0.03), 1)
```

    [1] 97.1 74.4 55.4 30.7

``` r
later <- expand.grid(years = 0:40, rate = c(0, 0.03, 0.05))
later$label <- paste0(100 * later$rate, "%")
later$worth <- present(100, later$years, later$rate)
ggplot(later, aes(years, worth, colour = label,
                  linetype = label)) +
  geom_line(linewidth = 1) +
  geom_text(data = subset(later, years == 40),
            aes(label = label), hjust = -0.2) +
  scale_colour_manual(values = c("#161c26", "#0f7981",
                                 "#8a4b00")) +
  scale_y_continuous(limits = c(0, 105)) +
  expand_limits(x = 44) +
  labs(x = "Years from now", y = "Worth today (US$)") +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## A big number that decides nothing

The doctor has been reading. "Heart disease costs a fortune. Surely that is the
argument."

In a real survey of US households, adults told that they have coronary heart disease
had about US\$ 281 billion spent on their care in
2022, broken wrists and bad teeth included. Even a perfect total would not help the
director, because it does not say what an action would take off it, what the action
costs or what patients get. A disease can cost a fortune while a given programme
against it does nothing.

{{% lectures/deeper %}}
Adding up what a disease costs
<!--slot-->

A study that adds up everything a disease costs a population is called a
**cost-of-illness** study. Ours uses a survey of people in households, in which each
person stands for many others by their **weight**.[^10]

The US\$ 281 billion is all care of those with heart
disease. Subtract what other adults cost on average, head for head, and
US\$ 191 billion remains. That
is still not the cost of heart disease. Those who have it are older, with a mean age
of 70 against
47, and age brings other
costs.

A guide to such studies notes that inconsistent methods and thin reporting make them
hard to interpret.[^11]

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
meps <- read.csv("../../data/meps.csv")
adults <- subset(meps, !is.na(heart)) # heart: told of CHD
adults$weight <- as.numeric(adults$weight)
chd <- subset(adults, heart == 1)
rest <- subset(adults, heart == 0)
per_head <- c(chd = weighted.mean(chd$spending, chd$weight),
              rest = weighted.mean(rest$spending, rest$weight))
billion <- sum(chd$weight) / 1e9
c(all = billion * per_head[["chd"]],
  above_rest = billion * (per_head[["chd"]] - per_head[["rest"]]))
```

           all above_rest 
      280.6210   191.0882 

{{% /lectures/code %}}

## The usual patient costs less

The director has read the result of our sum and picked out two words. "*On average*,"
says the director. "What does the usual patient cost?"

Line the patients up from cheapest to dearest and point at the one in the middle.
That cost is the **median**, as in [Meet the Patients](/lectures/biostatistics/intro/).

{{% lectures/keynumber %}}
US\$ 45
<!--slot-->

is what the middle patient in usual care cost in the year, so half cost no more. The
average in the same group was US\$ 177.

{{% /lectures/keynumber %}}

In usual care 19% cost nothing at all. Over both
groups, 62% cost less than the average,
or **mean**, of US\$ 305.

<figure id="fig-spread">
<img src="figures/fig-spread-1.svg" alt="Two histograms with long right tails, one above the other. In usual care most patients are piled below 100 dollars, the mean line stands near 177 and a few reach beyond 1,000. With the programme most lie between 100 and 500 dollars around a mean near 430, with a tail beyond 3,000." loading="lazy">
<figcaption>Figure 4: A few very costly patients stretch the tail. First-year cost per patient, simulated trial, invented prices.</figcaption>
</figure>

In <a href="#fig-spread" class="quarto-xref">Figure 4</a> most cost little and a few a fortune, and no tidy bell curve describes
that. Yet mean times patients is what gives the budget its total.

{{% lectures/code %}}

``` r
with(known, tapply(cost, arm, median))
```

    programme     usual 
        337.5      45.0 

``` r
mean(known$cost < mean(known$cost))
```

    [1] 0.6230159

``` r
with(known, mean(cost[arm == "usual"] == 0))
```

    [1] 0.1935484

``` r
averages <- data.frame(arm = names(means), cost = c(means))
averages$text <- paste("mean", round(averages$cost))
ggplot(known, aes(cost, fill = arm)) +
  geom_histogram(binwidth = 100, boundary = 0, colour = NA) +
  geom_vline(data = averages, aes(xintercept = cost),
             linetype = "dashed") +
  geom_text(data = averages, aes(cost + 60, Inf, label = text),
            hjust = 0, vjust = 1.5, inherit.aes = FALSE) +
  facet_wrap(~arm, ncol = 1, labeller = groups) +
  scale_fill_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = "First-year cost (US$, 2022)", y = "Patients") +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## A note that says what it left out

The note to the director says what was counted, from whose view, at what prices and in
which year's money. It cannot say whether the extra money is worth it, what happens
after the first year, or whether exercise does anything at all.

> In a **simulated** trial, at **invented** unit costs, a patient offered the exercise
> programme cost the payer on average US\$ 252.50 (2022) more in the first
> year than one given usual care, with plausible values from 148 to
> 357. This rests on the 252 of 302 patients with
> known costs. Adding lost days of work barely changes it. Fares and patients' time
> are not counted. For the budget, use the average. A patient in usual care cost
> US\$ 177 on average, although the middle patient cost
> US\$ 45.

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The trial in
    [trial.csv](/lectures/data/trial.csv) is simulated by us; the prices are in
    [unit-costs.csv](/lectures/data/unit-costs.csv). The same file holds two real
    hospital tariffs from Indonesia. The model in a later chapter uses the one for
    a heart attack.

[^2]: Suryawati, S., Nadjib, M., Hidayat, B., et al. (2022). *Pedoman Umum
    Penilaian Teknologi Kesehatan di Indonesia*. Komite Penilaian Teknologi Kesehatan.
    Jakarta: Badan Kebijakan Pembangunan Kesehatan.
    [Full text, in Indonesian](https://repository.badankebijakan.kemkes.go.id/id/eprint/5670/1/PEDOMAN%20UMUM%20PENILAIAN%20TEKNOLOGI%20KESEHATAN%20DI%20INDONESIA.pdf).
    For the effect on the budget it asks for the payer's view. Guidance; it has no
    DOI.

[^3]: A panel on methods in the United States advises showing two views, the
    health care sector's and society's, with a table of everything that each one
    includes: Sanders, G. D., Neumann, P. J., Basu, A., et al. (2016). Recommendations for
    conduct, methodological practices, and reporting of cost-effectiveness analyses:
    Second Panel on Cost-Effectiveness in Health and Medicine. *JAMA*, 316(10),
    1093--1103. <https://doi.org/10.1001/jama.2016.12195>. Guidance.

[^4]: This textbook goes through every step of the chapter. Drummond, M. F., Sculpher, M. J., Claxton, K., Stoddart, G. L., &
    Torrance, G. W. (2015). *Methods for the Economic Evaluation of Health Care
    Programmes* (4th ed.). Oxford University Press.

[^5]: World Bank, World Development Indicators,
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/), as collected in
    [spending.csv](/lectures/data/spending.csv).

[^6]: Turner, H. C., Lauer, J. A., Tran, B. X., Teerawattananon, Y., & Jit, M.
    (2019). Adjusting for inflation and currency changes within health economic
    studies. *Value in Health*, 22(9), 1026--1032.
    <https://doi.org/10.1016/j.jval.2019.03.021>

[^7]: Dewi, P. E. N., Thavorncharoensap, M., & Rahajeng, B. (2024). Cost--utility
    analysis of using high-intensity statin among post-hospitalized acute coronary
    syndrome patients. *The Egyptian Heart Journal*, 76, 47.
    <https://doi.org/10.1186/s43044-024-00478-2>

[^8]: Chavarina, K. K., Faradiba, D., Sari, E. N., Wang, Y., & Teerawattananon, Y.
    (2023). Health economic evaluations for Indonesia: a systematic review assessing
    evidence quality and adherence to the Indonesian Health Technology Assessment (HTA)
    Guideline. *The Lancet Regional Health - Southeast Asia*, 13, 100184.
    <https://doi.org/10.1016/j.lansea.2023.100184>

[^9]: Attema, A. E., Brouwer, W. B. F., & Claxton, K. (2018). Discounting in
    economic evaluations. *PharmacoEconomics*, 36(7), 745--758.
    <https://doi.org/10.1007/s40273-018-0672-z>

[^10]: Agency for Healthcare Research and Quality. Medical Expenditure Panel Survey,
    2022 full year file (HC-243), as collected in
    [meps.csv](/lectures/data/meps.csv). For statistical use only. The survey covers
    people in households, not those in institutions.

[^11]: Larg, A., & Moss, J. R. (2011). Cost-of-illness studies: a guide to critical
    evaluation. *PharmacoEconomics*, 29(8), 653--671.
    <https://doi.org/10.2165/11588380-000000000-00000>
