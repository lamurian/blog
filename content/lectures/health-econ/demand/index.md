---
title: What a Price Does to a Patient
description: >-
  The director would charge a small fee for each session and break even. We draw
  a demand curve, measure how strongly people react to a price, watch an easy
  comparison fail, and read an experiment that set the price by lot.
date: 2026-12-26T00:00:00.000Z
weight: 20
tags:
  - health-economics
  - r
math: true
params:
  kind: lecture
---


The doctor wants an exercise programme for every heart patient. The director,
who holds the budget, has found a way to have it and pay for it too. "Charge a small fee for each session," says the director, "and we break even."

It is a tempting sentence. It asks each patient for a little, asks the budget for
nothing, and comes with a sum that anybody can check. Let us check it.

## The sum that breaks even

To keep the sum small, we make up a clinic. Its weekly exercise class has 50
places and is full while it is free. The instructor and the room are paid by the
week, full or empty. A place costs what the course's list of unit costs gives for
one supervised session, a number that we **invented**.

The class costs US\$ 200 a week, in dollars of 2022, and a fee of US\$
4 from 50 patients brings in US\$ 200. The sum hides an
assumption: all who come for nothing will come for US\$ 4. For one patient
that is small change. For another it is the bus home.

{{% lectures/code %}}

``` r
units <- read.csv("../../data/unit-costs.csv")
fee <- units$usd[units$item == "session"] # invented, 2022 US$
places <- 50
week_cost <- places * fee    # paid whoever turns up
week_income <- places * fee  # everybody pays the fee
c(cost = week_cost, income = week_income)
```

      cost income 
       200    200 

{{% /lectures/code %}}

## Some stay away

Economists call the amount of something that people will take at each price the
**demand** for it, and the drawing of it against the price is a **demand curve**.
We do not know ours, so we invent one to learn how to read it.

Each row asks about the same patients: at this fee, how many would come? At
nothing, all 50. At US\$ 4, only
20.

<figure id="fig-demand">
<img src="figures/fig-demand-1.svg" alt="A line falls from 50 patients at no fee to 11 patients at a fee of 6 dollars. A shaded rectangle under the point at 4 dollars and 20 patients stands for an income of 80 dollars. A dashed curve of all fees and patient numbers that would bring in 200 dollars lies above and to the right of the demand line and never meets it." loading="lazy">
<figcaption>Figure 1: An invented demand curve for a weekly class of 50 places. Fees in US$ of 2022. The shaded area is the income at a fee of US$ 4. On the dashed line, fee times patients equals the weekly cost of US$ 200.</figcaption>
</figure>

To read <a href="#fig-demand" class="quarto-xref">Figure 1</a>, start at a price on the left, go across to the solid line,
then down to the number of patients. Economists put the price on the vertical
axis, which looks sideways if you draw causes along the bottom. It is a custom of
the trade.

The line slopes downwards: the higher the price, the fewer come. The shaded
rectangle, fee times patients, is the income: US\$
80 of the US\$ 200 needed. Income is
largest at US\$ 4 and falls after that, so
on this invented curve no fee pays for the class.

Had the clinic paid only for each patient who attends, the books would balance
with 20 patients as well as with 50.
Breaking even is easy if you do not mind who comes.

{{% lectures/code %}}

``` r
demand <- data.frame(fee = 0:6,  # invented, like the clinic
  patients = c(50, 41, 33, 26, 20, 15, 11))
demand$income <- demand$fee * demand$patients
demand
```

      fee patients income
    1   0       50      0
    2   1       41     41
    3   2       33     66
    4   3       26     78
    5   4       20     80
    6   5       15     75
    7   6       11     66

``` r
library(ggplot2)
even <- data.frame(patients = 25:50)
even$fee <- week_cost / even$patients
ggplot(demand, aes(patients, fee)) +
  annotate("rect", xmin = 0, xmax = 20, ymin = 0, ymax = 4,
           fill = "#0f7981", alpha = 0.15) +
  geom_path(colour = "#0f7981", linewidth = 1) +
  geom_point(size = 3) +
  geom_line(data = even, colour = "#8a4b00", linetype = "42",
            linewidth = 1) +
  annotate("text", x = 10, y = 2, label = "income\nUS$ 80",
           size = 4.5) +
  annotate("text", x = 31, y = 7, hjust = 0, size = 4.5,
           label = "income of US$ 200", colour = "#8a4b00") +
  annotate("text", x = 31, y = 1.4, label = "demand",
           colour = "#0f7981", size = 4.5) +
  scale_y_continuous(breaks = 0:8) +
  labs(x = "Patients who come",
       y = "Fee per session (US$, 2022)")
```

{{% /lectures/code %}}

## How much is "some"?

The curve falls, but how fast? "Three patients per dollar" depends on the dollar
and on the size of the clinic. So economists compare percentages. The **price
elasticity of demand** is the percentage change in quantity for each 1% change in
price. At -0.5, a price 10% higher goes with about 5% fewer patients; the minus
sign says that they move in opposite directions. Between 0 and -1, demand is
**inelastic**, and a higher price still raises income. Below -1 it is
**elastic**, and a higher price loses money.

With \(q\) for the number of patients and \(p\) for the price:

$$e = \frac{(q_2 - q_1) / q_1}{(p_2 - p_1) / p_1}$$

Between US\$ 2 and US\$ 4 our class goes from 33 patients to 20. We compute it once
as a rise in the fee, and once as a cut.

The same two points give -0.39 going up and -1.3 coming
down: inelastic one way, elastic the other. A percentage depends on where you
start. The repair is to start in the middle. The **arc elasticity** divides each
change by the average of the values before and after.

$$e_{arc} = \frac{(q_2 - q_1) \,/\, \frac{1}{2}(q_1 + q_2)}{(p_2 - p_1) \,/\, \frac{1}{2}(p_1 + p_2)}$$

Now both journeys give -0.74.

{{% lectures/code %}}

``` r
up <- ((20 - 33) / 33) / ((4 - 2) / 2)
down <- ((33 - 20) / 20) / ((2 - 4) / 4)
round(c(up = up, down = down), 2)
```

       up  down 
    -0.39 -1.30 

``` r
arc <- function(q1, q2, p1, p2) {
  quantity <- (q2 - q1) / ((q1 + q2) / 2)
  price <- (p2 - p1) / ((p1 + p2) / 2)
  quantity / price
}
round(c(up = arc(33, 20, 2, 4), down = arc(20, 33, 4, 2)), 2)
```

       up  down 
    -0.74 -0.74 

{{% /lectures/code %}}

## From free, percentages break

Our patients pay nothing today. A rise from US\$ 0 to US\$ 4 is what percentage?
Division by zero has no answer, though `R` bravely offers one.

The first line says that nobody reacts at all, which is nonsense: it divided by
an infinite percentage. The arc elasticity is -0.43.

But look at the last two numbers. A fee of US\$ 4 and one of US\$ 400 give the same
elasticity, if both leave 20 patients. From a price of zero, the change in price
divided by the average price is always 2. The elasticity is half the relative
change in patients, and the size of the fee has dropped out. We shall need this
twice.

{{% lectures/code %}}

``` r
((20 - 50) / 50) / ((4 - 0) / 0) # ordinary percentages
```

    [1] 0

``` r
round(c(fee_4 = arc(50, 20, 0, 4),
        fee_400 = arc(50, 20, 0, 400)), 2)
```

      fee_4 fee_400 
      -0.43   -0.43 

{{% /lectures/code %}}

## The easy comparison fails

Do real people take less care when it costs them more? The Medical Expenditure
Panel Survey records the care that people in US households used in 2022, and what
was paid for it.[^1] In our file, `spending` is everything paid for a person's
care, by anybody, apart from drugs bought without a prescription. Care that
nobody paid for is mostly not counted. Each person has a `weight`, the number of
residents that he or she stands for, so that our averages describe the US
population outside institutions.

We have 21,747 people. Counted with their weights,
15% had no spending at all.

Insurance lowers the price that a patient pays. So compare the insured with those
who had no insurance all year: who used care, how much was spent in US\$ of 2022,
and what percentage of it the family paid itself.

It looks like an answer. The families of the uninsured paid
35% of what was spent on them, against
13% for the insured. Only
45% of them had any spending, against
88%, and on average US\$
1,508 was spent
against US\$ 7,127.

Before you announce an elasticity, ask who these people are.

These are percentages. Health was rated in the interview, heart disease means an
adult was once told of coronary heart disease, and the last row counts the poor
and nearly poor. The groups are not alike. Only 1% of the
uninsured were 65 or older, because in the United States nearly everybody of that
age has public insurance. And "insured" is two crowds: those with public
insurance only are far more often old, unwell and poor than those with private
insurance. So compare people of the same age.

<figure id="fig-age">
<img src="figures/fig-age-1.svg" alt="Two lines across five age groups. The insured line runs from about 78 to 97 percent, the uninsured line from about 34 to 72 percent. Both rise from young adulthood to old age, and the insured are far higher in every group." loading="lazy">
<figcaption>Figure 2: People with any health care spending in 2022, by age and insurance, US households (MEPS), weighted. People without a recorded age are left out. Only 26 of the uninsured were 65 or older.</figcaption>
</figure>

The gap in <a href="#fig-age" class="quarto-xref">Figure 2</a> survives at every age. A linear regression, as in
[Drawing the Line](/lectures/biostatistics/cor/), can hold more things equal at
once. For adults from 18 to 64 we compare the gap before and after allowing for
age, sex, rated health and income.

The gap moves only from 40 to
36 percentage points. (We give no confidence
intervals, because our file lacks the variables that describe how the survey was
sampled.) Is the rest the price? We cannot know. People who expect to need care
have more reason to get insurance. Falling ill can be what gets somebody signed
up, so the arrow also runs backwards. Trust in doctors, or a clinic round the
corner, is in no column. Adjusting handles what was recorded, and price is
tangled with much that was not.

{{% lectures/code %}}

``` r
meps <- read.csv("../../data/meps.csv")
meps$weight <- as.numeric(meps$weight) # room for big sums
meps$any <- meps$spending > 0
nrow(meps)
```

    [1] 21747

``` r
round(100 * weighted.mean(!meps$any, meps$weight), 1)
```

    [1] 15.2

``` r
meps$cover <- ifelse(meps$insurance == "none",
                     "uninsured", "insured")
use <- function(d) c(
  people = nrow(d),
  any_pct = 100 * weighted.mean(d$any, d$weight),
  mean_usd = weighted.mean(d$spending, d$weight),
  family_pct = 100 * sum(d$paid * d$weight) /
    sum(d$spending * d$weight))
used <- sapply(split(meps, meps$cover), use)
round(used)
```

               insured uninsured
    people       20277      1470
    any_pct         88        45
    mean_usd      7127      1508
    family_pct      13        35

``` r
pct <- function(x, w) 100 * weighted.mean(x, w, na.rm = TRUE)
who <- function(d) c(
  aged_65_plus = pct(d$age >= 65, d$weight),
  fair_or_poor = pct(d$health >= 4, d$weight),
  heart_disease = pct(d$heart == 1, d$weight),
  poor_or_near = pct(d$poverty <= 2, d$weight))
kinds <- sapply(split(meps, meps$insurance), who)
round(kinds)
```

                  none private public
    aged_65_plus     1      12     34
    fair_or_poor     9       7     17
    heart_disease    1       3     10
    poor_or_near    23       6     36

``` r
meps$years <- cut(meps$age, c(-1, 17, 34, 49, 64, 120),
  labels = c("0-17", "18-34", "35-49", "50-64", "65+"))
ages <- aggregate(cbind(users = any * weight, weight) ~
                    years + cover, data = meps, sum)
ages$share <- 100 * ages$users / ages$weight
ggplot(ages, aes(years, share, colour = cover, shape = cover,
                 linetype = cover, group = cover)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  expand_limits(y = c(0, 100)) +
  labs(x = "Age (years)", y = "With any spending (%)",
       colour = NULL, shape = NULL, linetype = NULL)
```

``` r
adults <- subset(meps, age >= 18 & age <= 64 & !is.na(health))
plain <- lm(any ~ cover, data = adults, weights = weight)
held <- lm(any ~ cover + age + sex + factor(health) +
             factor(poverty), data = adults, weights = weight)
gap <- 100 * c(plain = coef(plain)[["coveruninsured"]],
               held = coef(held)[["coveruninsured"]])
round(gap)
```

    plain  held 
      -40   -36 

{{% /lectures/code %}}

## An experiment that set the price by lot

The way out is to stop people choosing their price. From 1974 to 1981 the RAND
Health Insurance Experiment, in six places in the United States, put about 2,000
families, with more than 5,800 people, on insurance plans by a random draw,
arranged to spread age, income and health evenly.[^2]

On the **free care** plan families paid nothing. On others they paid a share of
each bill, the **coinsurance rate**: 25%, 50% or 95%. A "mixed" plan charged 25%,
and 50% for dental and outpatient mental care; the "individual deductible" plan
charged 95% outside hospital and nothing inside. Above a yearly ceiling, set by
family income, care became free, and about one person in three who had a ceiling
reached it in a year.

Because nothing about a family, recorded or not, decided its price, the groups
differ at the start only by chance. A later difference larger than chance is the
work of the plan, **provided everybody stays where they were put**. Hold on to
that last clause.

We do not have RAND's raw data here. We type in the averages from a re-analysis
by Aron-Dine, Einav and Finkelstein, with their standard errors, adjusted for the
place and month in which a family joined. Spending is per person and year, in US\$
of 2011.

`any_pct` is the percentage with any spending in a year. The averages are per
person-year (one person for one year), but the lot was drawn for families, whose
members are alike. The
standard errors allow for that. Count families, not person-years, when you judge
how much evidence there is.

<figure id="fig-rand">
<img src="figures/fig-rand-1.svg" alt="Two panels of points with horizontal intervals, one row for each of five plans with cost sharing. All points lie to the left of the zero line of free care. The share with any care is lower by 5 to 17 points, spending by about 380 to 850 dollars. The 95 percent plan is furthest left in both. The spending intervals are wide, and that of the 50 percent plan just crosses zero." loading="lazy">
<figcaption>Figure 3: RAND Health Insurance Experiment, 1974 to 1981: each plan compared with free care, with 95% confidence intervals. On free care 93.1% had any spending in a year, and spending was US$ 2,170 per person (2011 US$). Published averages from Aron-Dine and others (2013), Table 2.</figcaption>
</figure>

Every plan with cost sharing used less than free care (the dashed line in
<a href="#fig-rand" class="quarto-xref">Figure 3</a>). On the 95% plan, the share with any spending fell from 93.1% to
76.1%. Spending fell from US\$ 2,170 to
US\$ 1,325, a drop of
39%, with a 95% confidence interval for
the drop from US\$ 612 to
US\$ 1,078.

The plans do not form a neat ladder, and the small 50% plan has an interval that
reaches past zero. In dollars, most of the drop is already there on the 25% plan:
the big step is from free to paying something. Spending in hospital moved much
less than spending outside it, perhaps because serious illness leaves less to
choose.

Now the elasticity, from free care to the 95% and the 25% plans.

The paper reports -0.234 and -0.180. We get
-0.242 and
-0.176. Close, because from zero the price drops
out. (With the ceiling, people on the 95% plan paid 76% of their bills on
average; that would change nothing.) Not exact, though. Could rounding of the
printed averages explain it?

No. Their number rests on something that the printed table does not show. Our
guess, and only a guess, is that they compared each pair of plans in a separate
adjusted analysis.

{{% lectures/code %}}

``` r
plans <- c("Free care", "25% share", "Mixed", "50% share",
           "Individual deductible", "95% share")
rand <- data.frame(
  plan = factor(plans, plans),
  families = c(626, 224, 172, 130, 451, 382),
  any_diff = c(0, -7.9, -5.3, -10.0, -12.4, -17.0), # points
  any_se = c(NA, 1.5, 1.5, 1.9, 1.2, 1.5),
  usd_diff = c(0, -648, -377, -535, -473, -845), # 2011 US$
  usd_se = c(NA, 152, 178, 283, 121, 119),
  gone_pct = c(12, 26, 26, 21, 28, 37)) # refused or left
rand$any_pct <- 93.1 + rand$any_diff  # 93.1: free care
rand$usd <- 2170 + rand$usd_diff      # 2170: free care
rand[c("plan", "families", "any_pct", "usd")]
```

                       plan families any_pct  usd
    1             Free care      626    93.1 2170
    2             25% share      224    85.2 1522
    3                 Mixed      172    87.8 1793
    4             50% share      130    83.1 1635
    5 Individual deductible      451    80.7 1697
    6             95% share      382    76.1 1325

``` r
two <- c("Any spending\n(percentage points)",
         "Spending per year\n(US$, 2011)")
side <- function(i, diff, se) data.frame(plan = rand$plan,
  diff = diff, se = se, what = factor(two[i], two))
both <- rbind(side(1, rand$any_diff, rand$any_se),
              side(2, rand$usd_diff, rand$usd_se))
ggplot(subset(both, plan != "Free care"), aes(diff, plan)) +
  geom_vline(xintercept = 0, linetype = "42") +
  geom_pointrange(aes(xmin = diff - 1.96 * se,
                      xmax = diff + 1.96 * se),
                  colour = "#0f7981") +
  facet_wrap(~what, scales = "free_x") +
  scale_y_discrete(limits = rev) +
  labs(x = "Difference from free care", y = NULL)
```

``` r
round(c(to_95 = arc(2170, 2170 - 845, 0, 0.95),
        to_25 = arc(2170, 2170 - 648, 0, 0.25)), 3)
```

     to_95  to_25 
    -0.242 -0.176 

``` r
ends <- expand.grid(free = c(2169.5, 2170.5),
                    less = c(844.5, 845.5))
round(range(with(ends, arc(free, free - less, 0, 0.95))), 4)
```

    [1] -0.2420 -0.2415

{{% /lectures/code %}}

## What the experiment does not settle

Remember the clause about staying put. Of those offered free care,
12% refused or left early; on the 95% plan,
37%. A plan that pays little is easy to turn down. If families
who expected large bills turned it down more often, those who remained were
healthier, and the plan looks thriftier than it is. Spending was also known from
claims, and there is less reason to send in a claim that will not be paid.

The authors of the re-analysis pushed both problems to a worst case. The drop in
the share with any spending, 95% against free care, then shrinks from about 17
points to 8, and the drop in average dollars does not survive. Their verdict:
price does affect spending, but the published sizes could be a good deal too
large.

You will meet "the RAND elasticity of -0.2" everywhere. It does not fall out of
the table above. It came from RAND's own model, built on the experiment, of how
episodes of illness start. Other reasonable ways of summing up the same plans
give anything from -0.04 to -0.6. Nor is it a constant of nature. These were
American families with adults under 62, about fifty years ago. Ours are heart
patients, many of them older, and they live somewhere else.

## Nobody wants an injection

A **want** is something a person would like to have. A **need**, as health
economists often use the word, is care that the person could benefit from.
**Demand** is what they will take at a given price, which also depends on what is
in their pocket. A man with high blood pressure and no complaints may need
treatment that he neither wants nor demands.

Why does anybody want care at all? Michael Grossman's answer, in 1972, was that
we want health, and care is one way to make it.[^3] In his model health is
a **stock**, rather like savings: it wears away, faster as we age, and we can top
it up with time and money. A session is bought for a benefit that comes later, if
at all, and that the buyer often cannot judge.

So a fee would be a fine filter if people gave up only the care that would not
help them. Do they?

## A price does not read the diagnosis

RAND asked. Two doctors, who did not know the plan, read the records of 1,132
adults admitted to hospital. They judged 22% of admissions inappropriate on plans
where every service cost something and 24% on free care, a difference that could
well be chance. Cost sharing did not pick out the needless ones.[^4]

Health itself mostly looked alike on both. For the average participant, free care made
no detectable difference to eight measures of health and health habits. It did
help people with poor eyesight to see better, and among people with low incomes
and high blood pressure it lowered the diastolic pressure by 3 mm Hg.[^5]

A later study is closer to a heart clinic. US public insurance for older people
gave 65-year-olds a yearly drug budget, beyond which the price of medicines
jumped, and the month of birth decided, almost by accident, how large it was.
Those with smaller budgets took fewer drugs, and more of them died: with a budget
about a quarter smaller, the monthly death rate was about 14% higher. People at high risk of a heart attack cut back
on statins more than people at low risk did.[^6] This was not an
experiment, though the design comes close to one.

Lower prices have effects too. In 2008 Oregon drew lots among uninsured people
with low incomes for the chance to apply for public insurance. In the first year
the winners used more care, had less medical debt and reported better health than
the losers.[^7] Economists call the extra care that people use when it is
cheap **moral hazard**. It sounds like an accusation, yet some of that care is
worth having.

## Back to the fee

What can we tell the director? We have no elasticity for our patients, but we can
ask what a range of them would mean. From free, the arc elasticity is
<span class="lc-nowrap">\((q_2 - q_1) / (q_1 + q_2)\),</span> which we turn round to find how many stay:

$$q_2 = q_1 \, \frac{1 + e}{1 - e}$$

Even with the mildest reaction the class loses money, about
US\$ 15 a week. With the strongest it loses
US\$ 150 and most of its patients.

These are not a forecast. The fee has dropped out of the formula, so the same
patient numbers would appear for a fee of US\$ 400, which nobody believes. They
were measured on other people, for other care, under plans with ceilings.

One conclusion needs no elasticity at all. At a fee equal to the cost of a place,
the class breaks even only if **not one patient** stays away. A higher fee needs
fewer patients, at US\$ 8 only 25, but it asks more of each. If the
clinic tries a fee, it should count who stops coming, and find out who they are.

{{% lectures/code %}}

``` r
e <- c(-0.04, -0.2, -0.6) # the range in the re-analysis
stay <- places * (1 + e) / (1 - e)
data.frame(elasticity = e, patients = round(stay, 1),
           income = round(fee * stay),
           short = round(week_cost - fee * stay))
```

      elasticity patients income short
    1      -0.04     46.2    185    15
    2      -0.20     33.3    133    67
    3      -0.60     12.5     50   150

{{% /lectures/code %}}

## What we can say

We can say that a price keeps care away. The experiment that set prices by lot
found less care wherever families paid a share, though it is less sure how much
less. A price does not reliably spare the care that is needed. And comparing the
insured with the uninsured does not measure its effect, however we adjust for
what was recorded.

We cannot say how many of our patients a fee would keep away, or whether those who
stay away needed the class. Nothing here says whether it does anybody good.

The director reads this twice. "So the fee may not pay for the class, and it may
send away the very people it is for." A long look out of the window. "Somebody has
to pay, though. When a person falls ill, who should it be?"

That is the question of
[Paying for Bad Luck](/lectures/health-econ/insurance/).

[^1]: Agency for Healthcare Research and Quality. (2024). *Medical Expenditure
    Panel Survey, HC-243: 2022 full year consolidated data file* &#91;Dataset&#93;.
    [Documentation and files](https://meps.ahrq.gov/mepsweb/data_stats/download_data_files_detail.jsp?cboPufNumber=HC-243).
    Our copy, [meps.csv](/lectures/data/meps.csv), keeps the people with a
    person-level weight and a few of the columns.

[^2]: Aron-Dine, A., Einav, L., & Finkelstein, A. (2013). The RAND Health
    Insurance Experiment, three decades later. *Journal of Economic Perspectives*,
    27(1), 197--222. <https://doi.org/10.1257/jep.27.1.197>. The figures used here
    are in its Tables 1 to 4. The shares refusing or leaving are adjusted for site
    and starting month, and leave out one site.

[^3]: Grossman, M. (1972). On the concept of health capital and the demand
    for health. *Journal of Political Economy*, 80(2), 223--255.
    <https://doi.org/10.1086/259880>

[^4]: Siu, A. L., Sonnenberg, F. A., Manning, W. G., Goldberg, G. A.,
    Bloomfield, E. S., Newhouse, J. P., & Brook, R. H. (1986). Inappropriate use of
    hospitals in a randomized trial of health insurance plans. *New England Journal
    of Medicine*, 315(20), 1259--1266.
    <https://doi.org/10.1056/NEJM198611133152005>

[^5]: Brook, R. H., Ware, J. E., Rogers, W. H., et al. (1983). Does free care
    improve adults' health? Results from a randomized controlled trial. *New
    England Journal of Medicine*, 309(23), 1426--1434.
    <https://doi.org/10.1056/NEJM198312083092305>

[^6]: Chandra, A., Flack, E., & Obermeyer, Z. (2024). The health costs of
    cost sharing. *The Quarterly Journal of Economics*, 139(4), 2037--2082.
    <https://doi.org/10.1093/qje/qjae015>

[^7]: Finkelstein, A., Taubman, S., Wright, B., et al. (2012). The Oregon
    health insurance experiment: evidence from the first year. *The Quarterly
    Journal of Economics*, 127(3), 1057--1106.
    <https://doi.org/10.1093/qje/qjs020>
