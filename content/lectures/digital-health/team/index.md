---
title: The Engineer Goes on Holiday
description: >-
  The engineer of an invented province takes a holiday, and we count how many
  people it takes to answer its simulated calls for help. Then we watch training
  drain away as staff leave, and put a name on every job.
date: 2025-06-28T00:00:00.000Z
weight: 210
tags:
  - digital-health
  - implementation
  - r
math: true
params:
  kind: lecture
---


A note hangs on the engineer's door: "Back on the 15th."

On the 2nd a health centre stops sending its visits. On the 3rd a new nurse
needs an account. On the 4th the records officer opens the engineer's cupboard,
looking for last night's copy of the records. It contains cables. Only now do we
learn what was in the engineer's head.

Last time we [asked the nurse first](/lectures/digital-health/needs/). Now
somebody has to look after what gets built. Our province and its platform, the
shared computers and services behind all its programs, are invented, and the
numbers about its places are **simulated**: made by a computer from rules that we
chose.

{{% lectures/code %}}

``` r
rollout <- read.csv("../files/rollout.csv")    # simulated
places <- read.csv("../files/facilities.csv")  # simulated
# Calls for help in each month, from the places then connected.
month <- aggregate(calls ~ month, data = rollout, FUN = sum)
sum(month$calls)
```

    [1] 3041

``` r
range(month$calls)
```

    [1]   3 312

{{% /lectures/code %}}

## One head is not a team

The director has a page headed "Computer matters". It has one line, and the line
says "the engineer". So we list what stopped. The list is invented, like
everybody on it.

{{% lectures/table %}}
<div class="table-scroll">

| The job                              | Who else could do it            |
|:-------------------------------------|:--------------------------------|
| Restart the server after a power cut | Nobody                          |
| Give a new nurse an account          | Nobody                          |
| Bring back last night's copy         | Nobody, we think                |
| Ring the network company             | Anyone with the contract number |

</div>
<!--slot-->
The last line is less comforting than it looks: nobody has the number.
{{% /lectures/table %}}

Some teams call this the **bus factor**: how many people a bus would have to hit
before a job stops. Ours is one, and it takes no bus. A fortnight's leave will
do. The engineer has done nothing wrong, since holidays are in the contract. The
cure starts with knowing how much work there is.

## Count the calls before the people

"How many people does it take to answer the telephone?" asks the director.

In 2022 and 2023 the platform logged 3,041 calls for help
(simulated). They came very unevenly:
3 in June 2022, the quietest month, and
312 in July 2023. A newly joined place rang about
9 times in its first month. After half a year it rang less
than once a month. Places joined in groups, so calls came
[in waves](/lectures/digital-health/scale/).

To turn calls into people we need the minutes each one takes, and those we have
to invent.

{{% lectures/walkthrough id="1" %}}
How many people does it take to answer the calls?
<!--slot-->

1.  Invent three kinds of call. Of every 10, 7 are settled
    by telephone in 10 minutes, 2 need a
    repair from afar of 45, and 1 needs a
    visit of 240. Weigh each time by its share.

    0.7 × 10 + 0.2 × 45 + 0.1 × 240 = 40
    minutes a call

2.  The months averaged 127 calls. Turn their minutes into hours.

    127 × 40 = 5,080 minutes

    5,080 / 60 = 85 hours

3.  We invent 100 hours a month that one person has free for calls, after
    leave, meetings and training.

    85 / 100 = 0.85
    of a person

4.  Now do the same for the fullest month.

    312 × 40 / 60 = 208 hours

    208 / 100 = 2.1
    people

{{% lectures/result %}}

An average month fits one person, with little to spare. The fullest month needs
more than two, so three.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{people} = \frac{\text{calls} \times m}{60 \times h}$$

\(m\) is the minutes a call takes on average, \(h\) the hours a month that one
person has for calls.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
kinds <- data.frame(
  kind = c("by telephone", "repair from afar", "visit"),
  share = c(0.7, 0.2, 0.1), minutes = c(10, 45, 240))
per_call <- sum(kinds$share * kinds$minutes)
hours <- 100   # a month that one person has free for calls
people <- function(calls, m = per_call) calls * m / 60 / hours
usual <- round(mean(month$calls))
full <- max(month$calls)
round(c(average = people(usual), fullest = people(full)), 2)
```

    average fullest 
       0.85    2.08 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

One call in ten, the visit, takes
60% of the time.

<figure id="fig-calls">
<img src="figures/fig-calls-1.svg" alt="Bars of calls for help for each of 24 months from January 2022 to December 2023. The first six months have very few calls. Later the bars jump every three months and then fall. Several peaks rise above the line for one person, and only July 2023 rises above the line for two people." loading="lazy">
<figcaption>Figure 1: Simulated calls for help in an invented province. The dashed lines show how many calls one and two people could take in a month, at our invented times.</figcaption>
</figure>

In <a href="#fig-calls" class="quarto-xref">Figure 1</a> one person would have coped, on paper, in
15 of the 24 months. Hiring for the average is the
trap. Even in an average month, a
person busy 85% of the time leaves callers waiting,
because [calls do not queue politely](/lectures/interoperability/adoption/).

{{% lectures/keynumber %}}
2.1 people
<!--slot-->

is what the calls of the fullest month ask for, against
0.85 of a person in an average one. Same invented
platform, same invented minutes.

{{% /lectures/keynumber %}}

We choose when places join, so borrow help for the first weeks of each wave
instead of employing the peak for ever. In
December 2023, with every wave behind us, 80 calls asked for
0.5 of a person. A holiday takes all of that
person away.

{{% lectures/takeaway %}}

Plan the hands for the full month, not the average one, and never have fewer
than two heads that know the job.

{{% /lectures/takeaway %}}

The invented minutes carry the whole answer, so change them before you believe it.

{{% lectures/deeper %}}
What if a call takes longer?
<!--slot-->
{{% lectures/table %}}
<div class="table-scroll">

| Minutes a call | Average month | Fullest month |
|---------------:|--------------:|--------------:|
|             20 |          0.42 |           1.0 |
|             40 |          0.85 |           2.1 |
|             60 |          1.27 |           3.1 |

</div>
<!--slot-->
People needed for the calls, with invented times.
{{% /lectures/table %}}

The need grows in step with the minutes and shrinks as the free hours grow. If a
call really takes half as long as we invented, half the hands will do. Before
using such a sum, time a few weeks of real calls. A month also hides its busy Mondays: the sum says how much
work there is, not how long a caller waits.

{{% lectures/code %}}

``` r
m <- c(20, per_call, 60)
round(rbind(average = people(usual, m), fullest = people(full, m)), 1)
```

            [,1] [,2] [,3]
    average  0.4  0.8  1.3
    fullest  1.0  2.1  3.1

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(ggplot2)
month$date <- as.Date(month$month)
one <- hours * 60 / per_call   # calls that one person can take
ggplot(month, aes(date, calls)) +
  geom_col() +
  geom_hline(yintercept = c(one, 2 * one), linetype = "dashed",
             colour = "#8a4b00", linewidth = 0.8) +
  annotate("text", x = as.Date("2021-12-15"),
           y = c(one, 2 * one) + 14, hjust = 0, colour = "#8a4b00",
           label = c("1 person", "2 people")) +
  scale_x_date(breaks = as.Date(c("2022-01-01", "2022-07-01",
                                  "2023-01-01", "2023-07-01")),
               labels = c("Jan\n2022", "Jul\n2022",
                          "Jan\n2023", "Jul\n2023")) +
  labs(x = NULL, y = "Calls in the month")
```

{{% lectures/then %}}
What if a call takes longer?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Not every call needs the engineer

A clinic does not send every cough to a surgeon. Help works the same way, in
**levels**.

{{% lectures/table %}}
<div class="table-scroll">

| Level  | Who                     | Passes on when                      |
|:-------|:------------------------|:------------------------------------|
| First  | Help desk, by telephone | A machine must be opened or visited |
| Second | Technician              | The program itself is wrong         |
| Third  | Builder or supplier     |                                     |

</div>
<!--slot-->
Each level writes down what it did before passing a call on.
{{% /lectures/table %}}

The first level needs a list of common troubles and the right to say "I do not
know" to somebody who does.

In our simulated province 18 of the 120
places have a technician of their own, among them all
10 hospitals. The other
102 can each name one member of staff who checks the
cable and the power and then rings. That person needs time for it, and a sheet of
paper, since the screen may be the thing that is broken.

A helper may see patients' records on the screen. Decide beforehand what the help
desk may open, and [keep a log](/lectures/interoperability/access/).

## Write it down before you pack

A **log book** is a dated list of what happened to the system and what somebody did
about it, in a shared file or a bound notebook. An invented entry:

> 3 May. Health centre 14 has sent nothing since Friday. The sending program had
> not started after a power cut. Started it, and the waiting visits went by
> themselves. To undo: stop it again. Next time the second person does this.

It says when, what was seen, what was done and how to undo it. It holds no
patient names and no passwords. Those live in a password safe, a program or a
sealed envelope, that at least two people can open.

A **handover** passes a job from one person to another, on purpose. Before a
holiday it is one sheet: what is half finished, what falls due, whom to ring.
Then comes the test. The second person does each job while the first watches and
says nothing, which is harder than it sounds. Try it with
[bringing back a copy](/lectures/digital-health/security/) and the
[paper forms for when the system stops](/lectures/digital-health/reliability/),
while the engineer is still in the building.

## A page with a name on every line

Now the director's page can be filled in. A **role** is something that somebody
answers for. One person may hold several, but each needs a name, and a second
for the holidays. Our characters have no names, so their titles stand in.

{{% lectures/table %}}
<div class="table-scroll">

| Role          | Name            | Stand-in       |
|:--------------|:----------------|:---------------|
| Owner         | Director        | Health officer |
| Clinical lead | Doctor          | Senior nurse   |
| Builder       | Engineer        | Supplier       |
| Keeper        | Engineer        | Technician 1   |
| Trainer       | Records officer | A nurse        |
| Help desk     | Technician 2    | Technician 1   |
| Security      | Technician 1    | Engineer       |

</div>
<!--slot-->
An invented page. The engineer still holds two roles, and neither alone.
{{% /lectures/table %}}

The **owner** decides what the system is for and finds the money. The **clinical
lead** can say that a change is unsafe for patients, and be heard. The
**builder** changes the programs and the **keeper** keeps them running, copies
included. The **trainer** sees that staff can use them, the **help desk** answers,
and **security** keeps strangers out. A supplier may build, but somebody of our
own still [answers for it](/lectures/digital-health/governance/). And a line
shared by two names with no first one is a trap: each assumes the other made the
copy.

## Training drains away

In our simulated province 1,675 of
4,132 staff, or
41%, have been trained to use the
system. That means they sat through a course, which is not the same as being
able.

Then people retire, move, or take a job at a bank. Think of a bucket with a hole
in it. We invent that 15 in 100 of the staff leave each year, and that each is
replaced by somebody who has not had the course.

{{% lectures/walkthrough id="2" %}}
How much training is left after a year?
<!--slot-->

1.  Of the 1,675 trained people, 15 in 100 leave.

    1,675 × 0.15 = 251

2.  Take them away.

    1,675 - 251 = 1,424

3.  Newcomers fill every post, so there are still 4,132 staff.

    1,424 / 4,132 = 34%

4.  Let a second year pass with no course.

    1,424 × 0.85 = 1,210

    1,210 / 4,132 = 29%

{{% lectures/result %}}

The share trained falls from 41% to
29% in two years, though nobody forgot a thing.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$T_t = T_0 \, (1 - q)^t$$

\(T_0\) is the number trained at the start, \(q\) the share leaving each year,
\(T_t\) the number still there after \(t\) years.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
staff <- sum(places$staff)
trained <- sum(places$trained)
leave <- 0.15                      # invented share leaving a year
gone <- round(leave * trained)
left <- trained - gone
again <- round((1 - leave) * left)
round(100 * c(trained, left, again) / staff)
```

    [1] 41 34 29

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

There are two obvious jugs. A **yearly round** is a course once a year for
people who have not had it; we invent 300 seats. **Training newcomers** means
teaching everyone who arrives, when they arrive. <a href="#fig-leak" class="quarto-xref">Figure 2</a> follows both.

<figure id="fig-leak">
<img src="figures/fig-leak-1.svg" alt="Four lines over ten years, all starting near 41 percent. With no more training the line falls below 10 percent. With a yearly round alone it rises a little and levels off under 50 percent. With newcomers trained it climbs steadily towards 90 percent. With both it reaches 100 percent in the fifth year." loading="lazy">
<figcaption>Figure 2: Share of staff trained in a simulated province, if 15 in 100 leave each year and a yearly round has 300 seats. All invented.</figcaption>
</figure>

The round alone disappoints. It settles where as much leaks out as is poured in:
300 seats a year against 15 in 100 leaving can never lift the number past
2,000, or 48% of the staff. Training
newcomers reaches 74% after five years, as untrained
old hands leave and trained people take their posts. Only the two together reach
everybody within these ten years.

The model is generous, since nobody forgets. Newcomers are also the bigger job, about 620 a year. Yet a place of
middling size gets only 3, too few for a
classroom. Teaching them has to happen near the desk, by a colleague who has been shown how to teach.

{{% lectures/takeaway %}}

Training is a bucket with a hole in it. Budget for the jug every year, and teach
newcomers when they arrive.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
Other holes, other jugs
<!--slot-->

With a yearly round of \(s\) seats and no other training, the number trained
moves by a simple rule, <span class="lc-nowrap">\(T_{t+1} = (1 - q) T_t + s\),</span> and stops changing at
<span class="lc-nowrap">\(T = s / q\),</span> where as many leave as are taught.

{{% lectures/table %}}
<div class="table-scroll">

| Leave a year | After 5 idle years | Level with 300 seats | Seats to stand still |
|------------:|------------------:|--------------------:|--------------------:|
|           5% |                31% |                 100% |                   84 |
|          15% |                18% |                  48% |                  251 |
|          25% |                10% |                  29% |                  419 |

</div>
<!--slot-->
All invented.
{{% /lectures/table %}}

The last column is the number of seats a year that keeps today's number trained.
Find your own share leaving in the staff records before choosing a row, and count
the people who move between your own places, who take their training with them.

{{% lectures/code %}}

``` r
q <- c(0.05, 0.15, 0.25)
holes <- data.frame(q,
  nothing = sapply(q, function(x) share(FALSE, 0, x)[6]),
  level = pmin(300 / q / staff, 1),
  hold = q * trained)
round(holes, 2)
```

         q nothing level   hold
    1 0.05    0.31  1.00  83.75
    2 0.15    0.18  0.48 251.25
    3 0.25    0.10  0.29 418.75

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The province's average hides the small places, where one farewell party can
remove all the training there is.

{{% lectures/deeper %}}
Where does the last trained person work?
<!--slot-->

Let each trained person stay with a chance of 85 in 100 a year, place by place,
for three years without training. We play that 2,000 times.

Today 2 of the simulated places have nobody trained.
After three idle years it is about 6, and in about 9 runs of
10 between 3 and 9. This takes each
person to leave on their own. Real teams sometimes leave together, which is
worse.

{{% lectures/code %}}

``` r
set.seed(210)
empty <- replicate(2000, sum(rbinom(nrow(places), places$trained,
                                    (1 - leave)^3) == 0))
sum(places$trained == 0)          # places with nobody trained now
```

    [1] 2

``` r
mean(empty)                       # after three years, on average
```

    [1] 6.1915

``` r
quantile(empty, c(0.05, 0.95))
```

     5% 95% 
      3   9 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# Share trained, year by year. Newcomers: all who arrive are taught.
# Seats: places on a yearly course for those not yet taught.
share <- function(newcomers, seats, q = leave) {
  t <- trained
  for (y in 1:10) {
    now <- (1 - q) * t[y] + if (newcomers) q * staff else 0
    t[y + 1] <- min(now + seats, staff)
  }
  t / staff
}
plans <- data.frame(year = 0:10,
  nothing = share(FALSE, 0), round = share(FALSE, 300),
  newcomers = share(TRUE, 0), both = share(TRUE, 300))
round(100 * plans[c(2, 6, 11), -1])
```

       nothing round newcomers both
    2       34    42        49   57
    6       18    45        74  100
    11       8    47        88  100

``` r
ggplot(plans, aes(year)) +
  geom_line(aes(y = 100 * both), colour = "#0f7981", linewidth = 1.2) +
  geom_line(aes(y = 100 * newcomers), colour = "#0f7981",
            linewidth = 1.2, linetype = "22") +
  geom_line(aes(y = 100 * round), colour = "#8a4b00", linewidth = 1.2) +
  geom_line(aes(y = 100 * nothing), colour = "#8a4b00",
            linewidth = 1.2, linetype = "22") +
  annotate("text", x = 10, y = c(94, 74, 53, 17), hjust = 1,
           colour = rep(c("#0f7981", "#8a4b00"), each = 2),
           label = c("both", "newcomers only", "yearly round only",
                     "no more training")) +
  scale_x_continuous(breaks = 0:5 * 2) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Years from now", y = "Staff trained (%)")
```

{{% lectures/then %}}
Other holes, other jugs
{{% /lectures/then %}}
{{% lectures/then %}}
Where does the last trained person work?
{{% /lectures/then %}}
{{% /lectures/code %}}

## What has been studied

Less than one would hope. A 2010 review of the health information technology
workforce found research still scarce.[^1] It reported
estimates for England and Australia of about one information technology worker to
every 50 other workers, counting, in England, health records staff too. At our
4,132 staff that would be some 80 people, so the
help desk is a small corner of the work. It is no target for us: those were
large, rich systems.

On training, an overview of 108 reviews found it among the most often named helps
for health workers taking up digital tools.[^2] The authors rated that
finding high in confidence. They also rated 99 of the reviews underneath very low
in quality. And they counted how often a thing was mentioned, which is not how
much it helps.

A second review mapped 30 studies of how nurses on hospital wards were taught
electronic records.[^3] Practice after the course, teaching close to the
start and skilled colleagues on hand seemed to help. Most studies came from the
United States, none assigned nurses to a course by lot, and the authors asked for
work on retraining. So our two jugs are arithmetic, not evidence.

## A job, not a favour

The cheapest help desk is a nurse who is good with computers, during lunch. It works
until the nurse wants lunch. Write the job down with its hours, take those hours
out of the old work, and give it a step upwards. A later paper on making digital
health grow in poorer countries, built on case studies and experts, says that
skilled technical staff are often in short supply and that roles must be
clear.[^4] Pay enough that training somebody is not a way of losing them.

## The 15th

The engineer comes back to a log book in three handwritings, and calls it the
best thing on the desk.

On Monday, pick one job that only one person can do, and let a second person do
it while the first one watches. Then count the calls in your fullest month and
the newcomers who have not been taught.

The team is there, and the data come in every night. For what? That is the next
chapter, [What Changed Because of It?](/lectures/digital-health/learning/)

[^1]: Hersh W (2010). The health information technology workforce:
    estimations of demands and a framework for requirements. *Applied Clinical
    Informatics*. <https://doi.org/10.4338/aci-2009-11-r-0011>

[^2]: Borges do Nascimento IJ, Abdulazeem H, Vasanthan LT, et al. (2023).
    Barriers and facilitators to utilizing digital health technologies by
    healthcare professionals. *npj Digital Medicine*.
    <https://doi.org/10.1038/s41746-023-00899-4>

[^3]: Nguyen OT, Vo SD, Lee T, Cato KD, Cho H (2024). Implementation and
    delivery of electronic health records training programs for nurses working in
    inpatient settings: a scoping review. *Journal of the American Medical
    Informatics Association*. <https://doi.org/10.1093/jamia/ocae228>

[^4]: Labrique AB, Wadhwani C, Williams KA, et al. (2018). Best practices
    in scaling digital health in low and middle income countries. *Globalization
    and Health*. <https://doi.org/10.1186/s12992-018-0424-z>
