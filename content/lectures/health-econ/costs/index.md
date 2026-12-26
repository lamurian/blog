---
title: What Does It Cost?
description: >-
  The doctor says four dollars a session. The director asks four dollars to
  whom, when, and if how many turn up. We add up a simulated trial, move money
  between years and countries, and find that the average hides most patients.
date: 2026-12-26T00:00:00.000Z
weight: 50
tags:
  - health-economics
  - r
math: true
params:
  kind: lecture
---


"Four dollars a session," says the doctor, as though that settles it.

The director holds the clinic's budget. Every dollar that goes to the exercise
programme is a dollar that somebody else does not get. The director waits for more.
There is no more.

"Four dollars to whom?" says the director at last. "Four dollars if how many turn
up? And what else happens to a patient on your programme that I end up paying for?"

The doctor looks at you.

## Multiply and hope

The quickest answer is to count the sessions and multiply by four. We have numbers
for that from a trial of 302 patients, half of them offered the programme and half
given usual care. **The trial is simulated.** Nobody was ever randomised. Only the
patients' age, sex and diagnosis come from our folder,[^1] and nothing in it can
show whether exercise works. It shows how to count.

The 151 patients offered the programme attended
70 sessions each on average, so the sessions came
to about US\$ 278 a patient, in US dollars of
2022.

"And without the programme," says the director, "these people would have cost me
nothing?"

They would not. Some would still have turned up without an appointment, or spent
nights in hospital, and a programme can change that too. The director is asking for
the *difference* between two futures. For that we need everything that might differ,
and a decision about whose money we count.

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

A **cost** is the value of something used up. Who notices that it is used up depends
on where they stand. This standpoint is called the **perspective**, and three are
common. The **payer** is whoever pays for the care, such as a national insurance or a
clinic. The **patient** sees what leaves their own pocket and their own day.
**Society** sees everything that is used up, whoever pays.

<div class="table-scroll">

| What happens | Payer | Patient | Society |
|:-----------------|:-----------------|:-----------------|:-----------------|
| A supervised session | pays for it | nothing, if covered | counts it |
| Visits and nights in hospital | pays for them | any share of the bill | counts them |
| The fare to the clinic | does not see it | pays it | counts it |
| Hours spent getting there and exercising | does not see them | gives them up | counts them |
| Paid work missed through illness | does not see it | may lose pay | counts it |
| A fee the patient pays for a session | pays that much less | pays it | nothing extra |

</div>

The last line catches many people. A fee moves money from one hand to another. It
uses up no room, nurse or hour, so society does not count it again. Such a payment is
called a **transfer**.

The same programme can therefore have three costs, all of them correct. What is not
correct is to report one without saying which. A panel on methods in the United
States advises showing two views, the health care sector's and society's, with a
table of everything that each one includes.[^2] Indonesia's guideline for health
technology assessment, revised in 2022, asks for society's view in the main analysis
and the payer's view for the effect on the budget.[^3]

The director's question is narrower: what comes out of the budget? So in this course
the **base case**, the main analysis, takes the payer's view. That is our choice and
not the Indonesian guideline's, which is one reason to show the wider view as well.

## Identify, measure, value

Costing has three steps, best kept apart.

1.  **Identify** what is used: sessions, visits, nights in hospital, days of work.
2.  **Measure** how much of each, for every patient.
3.  **Value** each unit with a price, or **unit cost**.

For patient <span class="lc-nowrap">\(i\),</span> the cost is every quantity times its unit cost, added up:

$$C_i = \sum_{j} q_{ij} \, c_j$$

Here \(q_{ij}\) is how much of resource \(j\) patient \(i\) used, and \(c_j\) is what one
unit of it costs.

The trial counted the quantities. The prices are in another file.

These four are marked `illustrative`, a polite word for **invented by us**. Do not
quote them to anybody. In real work they come from tariffs, accounts or a stopwatch,
and they are often where the argument is. The same file holds two real hospital
tariffs from Indonesia. The model in a later chapter uses the one for a heart attack.

Now we value each patient's year. Some answers about visits and nights never came
back, so first we see for whom we can do it.

The cost is missing for 50 of the 302 patients. We
leave them out here, which is fine for learning to count and risky for deciding
anything. [The Trial with a Price Tag](/lectures/health-econ/trial/) deals with them.

In the first year a patient on the programme cost US\$ 252.50 more,
on average, than one in usual care. That is the payer's view, for patients with known
costs, in this invented trial. A 95% confidence interval from a simple t test runs
from US\$ 148 to
357. Whether to trust it, with
costs as lopsided as these, is also a question for the trial chapter.

The average hides where the money goes, so we take it apart.

<figure id="fig-parts">
<img src="figures/fig-parts-1.svg" alt="Two panels of horizontal bars. In the programme arm, sessions cost about 278 dollars, nights about 120 and visits about 31. In usual care there are no sessions, nights cost about 137 and visits about 40." loading="lazy">
<figcaption>Figure 1: Mean first-year cost per patient in US$ of 2022, by resource, in the two arms of the simulated trial. Unit costs are invented.</figcaption>
</figure>

In <a href="#fig-parts" class="quarto-xref">Figure 1</a> the sessions account for the whole difference, and a little more. The
programme arm spends less on visits and nights, because we built the simulation that
way. It is no discovery. It shows that the price of a programme and its extra cost are
different numbers.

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

``` r
library(ggplot2)
parts <- data.frame(
  arm = rep(used$arm, 3),
  what = factor(rep(c("sessions", "visits", "nights"), each = 2),
                c("visits", "nights", "sessions")),
  usd = c(4 * used$sessions, 15 * used$visits, 60 * used$nights))
ggplot(parts, aes(usd, what, fill = arm)) +
  geom_col(width = 0.6, colour = NA) +
  geom_text(aes(label = round(usd)), hjust = -0.2, size = 4.5) +
  facet_wrap(~arm) +
  scale_fill_manual(values = c("#0f7981", "#8a4b00")) +
  expand_limits(x = 340) +
  labs(x = "Mean cost per patient (US$, 2022)", y = NULL) +
  theme(legend.position = "none",
        panel.grid.major.y = element_blank())
```

{{% /lectures/code %}}

## Add the days of work

Now we step back to society's view. The trial also asked how many days of paid work
each patient lost. The value of work not done is called a **productivity cost**, or an
indirect cost, to set it apart from the **direct** cost of the care itself. We price a
lost day at US\$ 10, again invented.

The extra cost goes from US\$ 252.50 to
US\$ 246.47. Both arms cost more,
and the difference hardly moves.

Before we report that the view makes no difference, look inside it. In these
invented data nobody aged 60 or older loses a paid day, so this way of counting gives
their time no value at all. That is an ethical choice dressed as arithmetic.

Worse, a patient on the programme went to about
70 sessions, and nobody wrote down the
fares or the hours. Suppose that each session cost the patient just one dollar, fare
and time together. Society's extra cost would then rise by about
US\$ 70, and each further dollar a
session would add as much again. Society's view is only as wide as what somebody
thought to record.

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

The director asked a second question: four dollars if how many turn up?

A cost that stays the same however many patients come is **fixed**. A cost that grows
with each patient is **variable**. Suppose, with numbers we invent for this section
alone, that a group session needs a room and a physiotherapist for US\$ 60, and each
patient who attends uses US\$ 1 of materials. One room holds up to 50.

The **average cost** is the total divided by the number of patients. The **marginal
cost** is what one more patient adds. With \(F\) for the fixed cost, \(v\) for the
variable cost of one patient and \(n\) patients:

$$\text{total} = F + vn, \qquad \text{average} = \frac{F}{n} + v,
\qquad \text{marginal} = v$$

<figure id="fig-group">
<img src="figures/fig-group-1.svg" alt="A falling curve of average cost, from 13 dollars with 5 patients through 4 dollars with 20 to 2.20 with 50. A flat dashed line for marginal cost stays at 1 dollar." loading="lazy">
<figcaption>Figure 2: Average and marginal cost per patient of one group session, by the number who come. Invented numbers: US$ 60 for the room and the physiotherapist, US$ 1 for each patient.</figcaption>
</figure>

So four dollars can be true, and true only for a room with 20 people in it. With 5
it is US\$ 13, with 50 it is
US\$ 2.20. Throughout, one more patient costs
US\$ 1.

Which number the director needs depends on the decision. To fill an empty place in a
group that meets anyway, take the marginal cost. To start a new group, take the whole
cost, room included. Patient number 51 is very expensive, because that one needs a
second room. And even an empty room has a price if something else could use it:
[nothing is free](/lectures/health-econ/scarcity/).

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

``` r
size <- data.frame(patients = 5:50)
size$average <- room / size$patients + each
ggplot(size, aes(patients, average)) +
  geom_line(colour = "#0f7981", linewidth = 1) +
  geom_hline(yintercept = each, colour = "#8a4b00",
             linetype = "dashed", linewidth = 1) +
  annotate("point", x = 20, y = 4, size = 3, colour = "#161c26") +
  annotate("text", x = 21, y = 4.8, hjust = 0,
           label = "20 patients: US$ 4 each") +
  annotate("text", x = 45, y = 3.1, label = "average",
           colour = "#0f7981") +
  annotate("text", x = 45, y = 1.6, label = "marginal",
           colour = "#8a4b00") +
  scale_y_continuous(limits = c(0, 13)) +
  labs(x = "Patients in the session",
       y = "Cost per patient (US$)")
```

{{% /lectures/code %}}

## Bring old money up to date

Costs often come from earlier studies, and a dollar or a rupiah buys less today than
it did in 2018. A general rise in prices is **inflation**. It is measured with a
**consumer price index** (CPI), which follows the price of a fixed basket of what
households buy. To move an amount from one year to another, multiply by the ratio of
the two indices.

Suppose a report puts a course of rehabilitation at Rp 10 million in 2018, an amount
we invent. We want it in US dollars of 2022. The indices and the exchange
rates are real, from the World Bank.[^4]

The column `rate` is the number of rupiah for one US dollar. There are two roads from
2018 rupiah to 2022 dollars: raise the price in Indonesia first and then convert, or
convert first and then raise it with prices in the United States.

The roads end in different places, US\$ 748 and
US\$ 819. Neither is a slip in arithmetic. They assume
different things about which prices move the cost. Best is to treat what is local and
what is traded across borders separately. When that cannot be done, a review of the
methods recommends the first road, **inflate, then convert**, if most of what is used
is local, such as staff and rooms, and the second if most of it is traded, such as
imported drugs and equipment.[^5] Exercise sessions are mostly people and rooms,
so we take the first. Say which road you took. A CPI is also about household
shopping, not hospital care, so treat the result as an estimate.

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

{{% /lectures/code %}}

## Change the currency, and ask why

An Indonesian study of stronger cholesterol drugs, for people who had been in
hospital with a heart attack or a threatened one, reports a cost of Rp 31.8 million
for each year of good health gained, with costs of 2022.[^6] What
that measure is will be the subject of
[How Much Is a Better Year?](/lectures/health-econ/outcomes/). Here it is simply an
amount in rupiah, and there are two ways to turn it into dollars.

The **market exchange rate** is what a bank uses. **Purchasing power parity** (PPP)
is the rate at which the same basket of goods and services costs the same in both
countries. Its unit is the **international dollar**, written Int\$ (PPP), which buys at
home about what one US dollar buys in the United States.

The same amount is about US\$ 2,144, at
Rp 14,850 for a dollar in 2022, and about
Int\$ (PPP) 6,474, at Rp 4,919 for an
international dollar in 2022. The second is about
3 times the first, and both are right, because they
answer different questions.

- **Market rate:** how many dollars is this? Use it to pay for imports, or to set it
  beside other costs in US dollars, such as those of our trial.
- **PPP:** how much would this money buy at home? Use it to compare how heavy a cost
  is in different countries.

PPP prices a basket from the whole economy, so it is no price list for hospitals.
This course turns rupiah into US dollars at the market rate, and labels every amount
adjusted for purchasing power as Int\$ (PPP).

{{% lectures/code %}}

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

A programme that protects hearts, if it does, would pay off for years. A dollar next year is not worth a dollar today, even when prices stand still.
Today's dollar could be put to work in the meantime, people would rather have good
things sooner, and we may well be richer later. Making future amounts smaller for this
reason is called **discounting**.[^7] It is not the correction for inflation,
though the arithmetic looks alike.

An amount \(C\) that falls \(t\) years from now has this **present value** at a
**discount rate** \(r\) a year:

$$PV = \frac{C}{(1 + r)^t}$$

Indonesia's guideline of 2017 asked for a rate of 3% a year,[^8] and the revision
of 2022 kept it. What is US\$ 100 in 1, 10, 20 and 40 years worth today?

A bill of US\$ 100 that arrives in 20 years counts as about
US\$ 55 today. The rate matters more the further we
look.

<figure id="fig-discount">
<img src="figures/fig-discount-1.svg" alt="Three lines start at 100. At 0 per cent the line stays at 100. At 3 per cent it falls to about 31 after 40 years, and at 5 per cent to about 14." loading="lazy">
<figcaption>Figure 3: Present value of US$ 100 received or paid up to 40 years from now, at discount rates of 0%, 3% and 5% a year.</figcaption>
</figure>

Should a year of health in the future shrink in the same way as money? The Indonesian
guideline says yes. Others argue for a lower rate for health, for instance because
people may value health more as they grow richer, and in 2018 the national guidelines
of Belgium, the Netherlands, Poland and Russia recommended different rates. The
question is open, and it matters for prevention, which spends now and gains later.
Our first year needs no discounting. The model in later chapters does.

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
            aes(label = label), hjust = -0.2, size = 4.5) +
  scale_colour_manual(values = c("#161c26", "#0f7981",
                                 "#8a4b00")) +
  scale_y_continuous(limits = c(0, 105)) +
  expand_limits(x = 43) +
  labs(x = "Years from now", y = "Present value (US$)") +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## A big number that decides nothing

The doctor has been reading. "Heart disease costs a fortune. Surely that is the
argument." A study that adds up everything a disease costs a population is called a
**cost-of-illness** study. We can try one with a real survey of people in households in
the United States in 2022, where each person stands for many others by their
**weight**.[^9]

Adults who had been told that they have coronary heart disease had about
US\$ 281 billion spent on their care in 2022.
That is a headline, and it is not the cost of heart disease, because it includes their
broken wrists and their bad teeth. Subtract what other adults cost on average, head
for head, and
US\$ 191 billion remains.
That is still not it: those with heart disease are older, with a mean age of
70 against
47, and age brings other
costs.

A guide to such studies notes that inconsistent methods and thin reporting make them
hard to interpret.[^10] Our further point is that even a perfect total would not
help the director. It does not say what an action would take off it, what the action
costs, or what patients get. A large total can sit beside a useless programme.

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

## What we can tell the director

> In a **simulated** trial, at **invented** unit costs, a patient offered the programme
> cost the payer on average US\$ 252.50 (2022) more in the first year than one given
> usual care, among the 252 of 302 patients with known costs.
> Adding lost days of work barely changes this. Fares and patients' time are not
> counted.

We can say what was counted, from whose view, at what prices and in which year's
money. We cannot say whether the extra money is worth it, what happens after the first
year, or whether exercise does anything at all.

## The usual patient costs less

The director reads it and circles two words. "*On average*. What does the usual
patient cost?"

<figure id="fig-spread">
<img src="figures/fig-spread-1.svg" alt="Two histograms with long right tails. In usual care most patients are piled below 100 dollars, the mean line stands near 177 and a few reach beyond 1,000. In the programme arm most lie between 100 and 500 dollars around a mean near 430, with a tail beyond 3,000." loading="lazy">
<figcaption>Figure 4: First-year cost of each patient with known costs in the simulated trial, US$ of 2022, at invented unit costs. The dashed line is the mean of each arm.</figcaption>
</figure>

Half of the patients in usual care cost
US\$ 45 or less, while their mean is
US\$ 177, and
19% of them cost nothing at
all. Over both arms, 62% of patients
cost less than the mean of US\$ 305.

The mean is still the number the budget needs, because mean times patients gives the
total. But it says little about any one patient. Most patients cost little, a few cost a
fortune, and a tidy bell curve describes neither. How to model
costs like these is the business of
[Most Patients Cost Nothing](/lectures/health-econ/expenditure/).

For more on every step here, see the textbook by Drummond and colleagues.[^11]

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
ggplot(known, aes(cost, fill = arm)) +
  geom_histogram(binwidth = 100, boundary = 0, linewidth = 0.2) +
  geom_vline(data = averages, aes(xintercept = cost),
             linetype = "dashed") +
  facet_wrap(~arm, ncol = 1) +
  scale_fill_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = "First-year cost (US$, 2022)", y = "Patients") +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The trial in
    [trial.csv](/lectures/data/trial.csv) is simulated by us; the prices are in
    [unit-costs.csv](/lectures/data/unit-costs.csv).

[^2]: Sanders, G. D., Neumann, P. J., Basu, A., et al. (2016). Recommendations for
    conduct, methodological practices, and reporting of cost-effectiveness analyses:
    Second Panel on Cost-Effectiveness in Health and Medicine. *JAMA*, 316(10),
    1093--1103. <https://doi.org/10.1001/jama.2016.12195>. Guidance.

[^3]: Suryawati, S., Nadjib, M., Hidayat, B., et al. (2022). *Pedoman Umum
    Penilaian Teknologi Kesehatan di Indonesia*. Komite Penilaian Teknologi Kesehatan.
    Jakarta: Badan Kebijakan Pembangunan Kesehatan.
    [Full text, in Indonesian](https://repository.badankebijakan.kemkes.go.id/id/eprint/5670/1/PEDOMAN%20UMUM%20PENILAIAN%20TEKNOLOGI%20KESEHATAN%20DI%20INDONESIA.pdf).
    Guidance; it has no DOI.

[^4]: World Bank, World Development Indicators,
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/), as collected in
    [spending.csv](/lectures/data/spending.csv).

[^5]: Turner, H. C., Lauer, J. A., Tran, B. X., Teerawattananon, Y., & Jit, M.
    (2019). Adjusting for inflation and currency changes within health economic
    studies. *Value in Health*, 22(9), 1026--1032.
    <https://doi.org/10.1016/j.jval.2019.03.021>

[^6]: Dewi, P. E. N., Thavorncharoensap, M., & Rahajeng, B. (2024). Cost--utility
    analysis of using high-intensity statin among post-hospitalized acute coronary
    syndrome patients. *The Egyptian Heart Journal*, 76, 47.
    <https://doi.org/10.1186/s43044-024-00478-2>

[^7]: Attema, A. E., Brouwer, W. B. F., & Claxton, K. (2018). Discounting in
    economic evaluations. *PharmacoEconomics*, 36(7), 745--758.
    <https://doi.org/10.1007/s40273-018-0672-z>

[^8]: Chavarina, K. K., Faradiba, D., Sari, E. N., Wang, Y., & Teerawattananon, Y.
    (2023). Health economic evaluations for Indonesia: a systematic review assessing
    evidence quality and adherence to the Indonesian Health Technology Assessment (HTA)
    Guideline. *The Lancet Regional Health - Southeast Asia*, 13, 100184.
    <https://doi.org/10.1016/j.lansea.2023.100184>

[^9]: Agency for Healthcare Research and Quality. Medical Expenditure Panel Survey,
    2022 full year file (HC-243), as collected in
    [meps.csv](/lectures/data/meps.csv). For statistical use only. The survey covers
    people in households, not those in institutions.

[^10]: Larg, A., & Moss, J. R. (2011). Cost-of-illness studies: a guide to critical
    evaluation. *PharmacoEconomics*, 29(8), 653--671.
    <https://doi.org/10.2165/11588380-000000000-00000>

[^11]: Drummond, M. F., Sculpher, M. J., Claxton, K., Stoddart, G. L., &
    Torrance, G. W. (2015). *Methods for the Economic Evaluation of Health Care
    Programmes* (4th ed.). Oxford University Press.
