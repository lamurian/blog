---
title: The Nurse Decides
description: >-
  One rule for home visits, and two nurses who carry it out differently and are
  both right. We write the chain from paper to door, run the rule in 72
  simulated health centres, and ask what has to be there, who may decide, what
  to watch and when to stop.
date: 2024-12-21T00:00:00.000Z
weight: 200
tags:
  - health-policy
  - implementation
  - simulation
  - r
aliases:
  - /lectures/health-system/implementation/
  - /lectures/health-system/implementation/slide/
params:
  kind: lecture
---


Two health centres in two villages had the same rule for a month: on every day
the door is open, 4 home visits to people with high blood pressure.

One morning both had 3 nurses in and 50 people at
the door. The nurse by the river made all 4 visits, and
10 people went home unseen. The nurse on the hill made none,
and 4 went home unseen.

"One of you is not following the rule," says the adviser.

"The paper says 4," says the nurse by the river. "I went."

"I had 50 people at the door," says the nurse on the hill. "Which
of them should I have left standing?"

"They are both right," says the doctor.

The district, its villages and its nurses are **invented** or **simulated**.
Visits [held up best in the futures we invented](/lectures/health-systems/robust/),
and the health office is trying the rule before anybody votes. The sum behind
visits charged nothing for finding the people, which means measuring in every
house. Somebody still has to knock.

{{% lectures/code %}}

``` r
staff <- read.csv("../files/staff.csv")   # simulated
said <- read.csv("../files/documents.csv") # invented
# the rules of our small simulation, all ours
rule <- list(
  owed = 4,        # home visits a day the door is open
  trip = 45,       # minutes a visit, walk included (invented)
  day = 420,       # minutes of a nurse's day
  patient = 27,    # nursing minutes a patient, other work included
  present = 220 / 300, # chance that a nurse in post is there
  days = 300)      # open days in a year

# One day at a centre. habit: the share of the visits' time that
# is set aside before the door opens.
one_day <- function(nurses, door, habit) {
  time <- nurses * rule$day
  need <- rule$owed * rule$trip
  left <- time - door * rule$patient
  minutes <- pmin(time, need, pmax(habit * need, left))
  visits <- floor(minutes / rule$trip)
  seen <- pmin(door,
    floor((time - visits * rule$trip) / rule$patient))
  list(visits = visits, seen = seen, home = door - seen)
}
morning <- list(nurses = 3, door = 50) # one morning
queue_first <- one_day(morning$nurses, morning$door, 0)
visits_first <- one_day(morning$nurses, morning$door, 1)
rbind(queue_first = unlist(queue_first),
      visits_first = unlist(visits_first))
```

                 visits seen home
    queue_first       0   46    4
    visits_first      4   40   10

{{% /lectures/code %}}

## The queue writes the policy

The health officer has
[the interviews](/lectures/health-systems/documents/), invented like the rest. A
nurse: "On Tuesdays I go. The other days the queue wins." The head of a centre: "I report that visits are done. Some are."

The adviser smells cheating. But in 1980 Michael
Lipsky wrote about public servants who meet people face to face. They have less
time, information and means than each case asks for, and still have to decide.
Lipsky called them **street-level bureaucrats**, and the room in which they choose
is their **discretion**.

As Lucy Gilson quotes Lipsky, their decisions, their routines
and "the devices they invent to cope with uncertainties and work pressures,
effectively become the public policies they carry out".[^1] What reaches
the public is what the last person in the chain can make of the paper. Gilson's
reading of later studies is that such workers generally do not set out to defeat
a policy's aims.

Walker and Gilson asked nurses in busy city clinics in South Africa about new
national policies, the ending of fees among them. Their own views and values
shaped what they did, they felt left out of the change, and it had been planned
with too little thought for people and money.[^2]

The first misreading is to answer with a stricter rule. Gilson warns that
tighter control can make such workers less able to respond to the person in
front of them. Nor
is every free choice a kind one: the same room lets somebody decide who is worth
the trouble.

## Write the chain down

The doctor proposes to write out everything that must happen between the paper
and a lower pressure, and what we take for granted at each step.

{{% lectures/table %}}
<div class="table-scroll">

| Link                      | What we assume                         |
|:--------------------------|:---------------------------------------|
| A day and money are there | The budget arrives, the day is given   |
| A visitor goes out        | The queue leaves the time              |
| The door is found         | Somebody knows who, and where          |
| Somebody says yes         | People are at home and willing         |
| The visit does its work   | Pressure is measured well and acted on |

</div>
<!--slot-->
The chain of one visit, invented district.
{{% /lectures/table %}}

Such a chain, with its assumptions, is a **theory of change**. British research
guidance calls it programme theory: how a thing is expected to work, and under
what conditions.[^3] The first link is shaky where
[budgets signed in January arrive in November](/lectures/health-systems/money/).
The third is the one our sum gave away free.

## Five good links, one poor chain

Now give each link a share, **invented**. "Eighty in a hundred at each," says
the director, "is good."

{{% lectures/walkthrough id="1" %}}
What is left after five links?
<!--slot-->

1.  Five links that each pass 80 in 100. Multiply.

    0.8 × 0.8 × 0.8 × 0.8 × 0.8 = 0.33

2.  Real chains are uneven. Ours passes 90, 50, 70, 90 and 80.

    0.9 × 0.5 × 0.7 × 0.9 × 0.8 = 0.23

3.  Add 10 points to the weakest link.

    0.9 × 0.6 × 0.7 × 0.9 × 0.8 = 0.27

4.  Or add them to a strong one.

    1.0 × 0.5 × 0.7 × 0.9 × 0.8 = 0.25

{{% lectures/result %}}

Five links of 80 leave 33 in 100. The same ten points bring
4 more visits at the weakest link and
2 at a strong one.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}
<figure id="fig-chain">
<img src="figures/fig-chain-1.svg" alt="Six horizontal bars. Visits owed: 100. After each link in turn: 90, 45, 32, 28, 23." loading="lazy">
<figcaption>Figure 1: Of 100 visits owed by the rule, those left after each link. The shares are invented. Grey is what has been lost.</figcaption>
</figure>

In <a href="#fig-chain" class="quarto-xref">Figure 1</a>, look at the weakest link first, and then ask what ten points
there cost.

{{% lectures/deeper %}}
When multiplying misleads
<!--slot-->

Multiplying supposes that each share is the share of what reached that link,
which is how we have defined it. It does not suppose that links are independent
of your repairs. Send visitors out more often and they may reach the far houses,
where fewer doors are found, so the third share falls as the second rises.

Why the weakest link? Raise a share from 50 to 60 and the whole chain grows by a
fifth, because 60 is a fifth more than 50. Raise one from 90 to 100 and the
chain grows by a ninth. For the same *relative* rise, say a tenth of what each
link has now, every link gives the same.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
link <- c("A day and money\nare there" = 0.9,
          "A visitor\ngoes out" = 0.5,
          "The door\nis found" = 0.7,
          "Somebody\nsays yes" = 0.9,
          "The visit does\nits work" = 0.8)
of_hundred <- 100 * cumprod(link)
even <- 0.8^5
weak <- replace(link, 2, link[[2]] + 0.1)
strong <- replace(link, 1, link[[1]] + 0.1)
round(c(even = 100 * even, now = prod(link) * 100,
  mend_weakest = prod(weak) * 100,
  mend_strong = prod(strong) * 100))
```

            even          now mend_weakest  mend_strong 
              33           23           27           25 

``` r
library(ggplot2)
step <- c("Visits owed", names(link))
chain <- data.frame(step = factor(step, rev(step)),
                    left = c(100, of_hundred))
ggplot(chain, aes(y = step)) +
  geom_col(aes(x = 100), fill = "#d5d8dc", width = 0.65) +
  geom_col(aes(x = left), fill = "#0f7981", width = 0.65) +
  geom_text(aes(x = left, label = round(left)), hjust = -0.25) +
  scale_x_continuous(limits = c(0, 112),
                     breaks = c(0, 50, 100)) +
  labs(x = "Of 100 visits owed", y = NULL)
```

{{% /lectures/code %}}

## Seventy-two places, one rule

"Why did the river and the hill differ?" asks the adviser. We give the same
rule to the province's 72 health centres, with the nurses and queues of
[Enough Nurses, Wrong Places](/lectures/health-systems/workforce/), in a **small
simulation of our own**. Its rules:

- A nurse works 7 hours, is there on 220 of 300 open days, and needs
  27 minutes for a patient, other work included.
- A visit takes 45 minutes with the walk.
- Each centre has a habit, drawn by lot: the share of the visiting time set
  aside before the door opens, from none to all. The other visits happen only if
  the queue leaves time.
- A visit finds somebody with a chance of 60 to 90 in 100, also by lot.

Like the sum, it supposes a ready list of who has high pressure.

{{% lectures/walkthrough id="2" %}}
One morning, two habits
<!--slot-->

1.  Three nurses give 3 × 420 minutes.

    1,260 minutes

2.  Fifty people need 50 × 27, more than there is.

    1,350 minutes

3.  **Queue first.** No time is left over, so no visits. The minutes are enough
    for 46 people.

    4 go home

4.  **Visits first.** Set aside 4 × 45 =
    180 minutes. The other
    1,080 are enough for
    40 people.

    10 go home

{{% lectures/result %}}

4 visits cost
6 people their turn that day.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

Each nurse is choosing whom to miss. Now the whole year.

<figure id="fig-places">
<img src="figures/fig-places-1.svg" alt="72 points rising from 0 to 85 per cent, a few at zero and the rest climbing without a level that most share. Centres beyond 80 km of the capital lie mostly low. The middle centre reaches 56." loading="lazy">
<figcaption>Figure 2: One rule in 72 simulated health centres: of 100 home visits owed in a year, those that reached somebody. Centres in order, lowest first. Distance is from the capital.</figcaption>
</figure>

The same sentence on paper gave 4 centres where no
visit reached anybody, and 13 where more than 75 of
every 100 owed did (<a href="#fig-places" class="quarto-xref">Figure 2</a>). The middle centre reached
56.

{{% lectures/keynumber %}}
0 to 85
<!--slot-->

of 100 owed visits reach somebody, from the lowest of 72 simulated centres to
the highest, under one rule.

{{% /lectures/keynumber %}}

Within 40 km of the capital the middle centre reaches
69 in 100, beyond 80 km 32.

The second misreading is that the low centres have stubborn nurses. In a
simulation we can take away one difference at a time.

<figure id="fig-why">
<img src="figures/fig-why-1.svg" alt="Five rows of dots from 0 to 100 per cent. The middle half of centres spans 34 points as it is, 13 with nurses shared as queues are, 29 with one habit for all, 33 with every door as easy to find, and 5 with all three alike." loading="lazy">
<figcaption>Figure 3: The same 72 simulated centres with one difference removed at a time. Each dot is a centre.</figcaption>
</figure>

As it is, the middle half of the centres spans 34 points. With
nurses shared out as the queues are, it spans 13. One habit for all
leaves 29, equal doors 33. In our rules the queue matters
most (<a href="#fig-why" class="quarto-xref">Figure 3</a>).

{{% lectures/takeaway %}}

Before blaming the last person in the chain, ask what the chain left that person
to work with.

{{% /lectures/takeaway %}}

A centre at zero needs both, a queue that leaves no time and a habit of serving
it first. All of this is a finding about our rules, not about nurses.

{{% lectures/deeper %}}
What we built in, and other lots
<!--slot-->

Every centre owes the same four visits, whatever its size. The habit is all the
discretion our nurses have, and it is one number fixed for a year. A real nurse changes it by the day, by who is waiting and by who was
rude on Monday. Nurses walk the same 45 minutes to every house, which is
generous to far villages. A visit that finds nobody costs as much as one that
does. Volunteers are left out.

With all three differences removed, centres still run from
48 to 64 in
100: luck, and the fact that a nurse cannot be cut in halves. Sharing out whole
nurses also makes 501 of them where there were
498.

The figures use seed 2112. With five other seeds for habits, doors and daily
luck, the middle centre reaches between 56 and
59 in 100, and the highest between
84 and 89.

{{% lectures/code %}}

``` r
again <- t(sapply(1000 * 1:5, function(s) {
  set.seed(s)
  h <- runif(n)
  f <- runif(n, 0.6, 0.9)
  r <- year(habit = h, found = f, seed = s)$reached
  c(seed = s, lowest = min(r), middle = median(r),
    highest = max(r))
}))
round(again, 2)
```

         seed lowest middle highest
    [1,] 1000      0   0.57    0.84
    [2,] 2000      0   0.59    0.87
    [3,] 3000      0   0.56    0.89
    [4,] 4000      0   0.59    0.88
    [5,] 5000      0   0.58    0.85

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
n <- nrow(staff)
set.seed(2112)
lot <- data.frame(habit = runif(n), found = runif(n, 0.6, 0.9))

# A year in every centre. Returns the share of owed visits that
# reached somebody, and the extra people sent home a day.
year <- function(nurses = staff$filled, habit = lot$habit,
                 found = lot$found, seed = 2112) {
  habit <- rep_len(habit, n)
  found <- rep_len(found, n)
  out <- sapply(seq_len(n), function(i) {
    set.seed(seed + i)
    here <- rbinom(rule$days, nurses[i], rule$present)
    door <- rpois(rule$days, staff$visits[i])
    d <- one_day(here, door, habit[i])
    reached <- rbinom(rule$days, d$visits, found[i])
    none <- pmin(door, floor(here * rule$day / rule$patient))
    c(reached = sum(reached) / (rule$owed * rule$days),
      extra = mean(none - d$seen))
  })
  data.frame(t(out))
}
places <- cbind(staff, lot, year())
round(quantile(places$reached, c(0, 0.25, 0.5, 0.75, 1)), 2)
```

      0%  25%  50%  75% 100% 
    0.00 0.36 0.56 0.70 0.85 

``` r
places$far <- cut(places$km, c(0, 40, 80, Inf), labels = c(
  "within 40 km", "40 to 80 km", "beyond 80 km"))
by_far <- aggregate(cbind(reached, extra) ~ far, places, median)
by_far
```

               far   reached      extra
    1 within 40 km 0.6908333 0.08666667
    2  40 to 80 km 0.5558333 0.58333333
    3 beyond 80 km 0.3204167 1.55000000

``` r
places$order <- rank(places$reached, ties.method = "first")
ggplot(places, aes(order, 100 * reached,
                   colour = far, shape = far)) +
  geom_hline(yintercept = 100 * median(places$reached),
             linetype = "dashed", colour = "#484d54") +
  geom_point(size = 2.4) +
  annotate("text", x = 1, y = 100 * median(places$reached) + 5,
           label = "middle centre", hjust = 0,
           colour = "#484d54") +
  scale_colour_manual(values = c("#0f7981", "#6a4c93",
                                 "#8a4b00")) +
  scale_shape_manual(values = c(16, 15, 17)) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Health centres, lowest to highest",
       y = "Owed visits that reached (%)",
       colour = NULL, shape = NULL) +
  theme(legend.position = "bottom")
```

``` r
# nurses shared out as the patients at the door are
shared <- round(staff$visits * sum(staff$filled) /
                  sum(staff$visits))
worlds <- list(
  "As it is" = places,
  "Nurses shared\nas queues are" = year(nurses = shared),
  "One habit\nfor all" = year(habit = 0.5),
  "Every door as\neasy to find" = year(found = 0.75),
  "All three\nalike" = year(shared, 0.5, 0.75))
half <- sapply(worlds, function(w)
  quantile(w$reached, c(0.25, 0.75)))
round(100 * half)
```

        As it is Nurses shared\nas queues are One habit\nfor all
    25%       36                           45                 41
    75%       70                           58                 70
        Every door as\neasy to find All three\nalike
    25%                          37               54
    75%                          70               59

``` r
width <- of100(half[2, ]) - of100(half[1, ])
```

``` r
dots <- do.call(rbind, lapply(names(worlds), function(w)
  data.frame(world = w, share = 100 * worlds[[w]]$reached)))
dots$world <- factor(dots$world, rev(names(worlds)))
set.seed(4)
ggplot(dots, aes(share, world)) +
  geom_point(colour = "#0f7981", size = 1.7, alpha = 0.7,
             position = position_jitter(width = 0,
                                        height = 0.18)) +
  scale_x_continuous(limits = c(0, 100)) +
  labs(x = "Owed visits that reached (%)", y = NULL)
```

{{% lectures/then %}}
What we built in, and other lots
{{% /lectures/then %}}
{{% /lectures/code %}}

## Say what may bend

The director wants every centre to do it the same way. The nurse on the hill
wants to visit on market day, when half the village is in one place.

Doing what was planned is **fidelity**. Changing it to fit the place is
**adaptation**. Some changes help, and some quietly remove the point. The same guidance
suggests holding steady what each part is *for* more than its exact form.

{{% lectures/table %}}
<div class="table-scroll">

| Stays                                       | May bend                      |
|:-----------------------------------|:-----------------------------------|
| Far houses are looked for too               | The day, nurse or volunteer   |
| Pressure is measured properly               | House or market               |
| A high reading reaches somebody who can act | Phone, paper or walking there |

</div>
<!--slot-->
Our proposal, to be argued with those who do the work.
{{% /lectures/table %}}

## Who is allowed to decide

The head of a centre asks, "May I?"

Thomas Bossert asked which tasks are formally handed down to local officials,
and with how much choice. That is **decision space**.[^4]

{{% lectures/table %}}
<div class="table-scroll">

| About    | May the head of our centre...         | Invented answer |
|:---------|:--------------------------------------|:----------------|
| Staff    | give a nurse's afternoon to visits?   | Yes             |
| Staff    | take on a volunteer?                  | No              |
| Money    | pay that volunteer's petrol?          | No line for it  |
| Medicine | let a nurse renew tablets at a house? | A doctor signs  |

</div>
<!--slot-->
The decision space of one invented centre.
{{% /lectures/table %}}

Discretion is what people do when the paper runs out; decision space is what the
paper allows.

## What had to be there in Ghana

In Kumasi in Ghana, chance chose 16 of 32 health centres where nurses would
treat high blood pressure. Two nurses a centre had three days of training,
repeated each year. They had written treatment steps with named medicines, saw
patients monthly and sent those at high risk to hospital. The medicines were
free for a year, and these patients, like the others, got health
insurance.[^5] In the authors' analysis pressure fell 3.6 mm Hg more
with the nurses than with insurance alone; [Randomise the Village](/lectures/community-epidemiology/trial/) tells
that story.

The authors wrote in 2018 that the health service had no policy letting nurses
prescribe these medicines, a major challenge to spreading the plan. That is
decision space.

The real data show 16 centres that were not alike. Their nursing staff
ran from 15 to 180, and
7 had no doctor. Even the smallest had more nurses
than our typical centre, which has 7.

{{% lectures/code %}}

``` r
ghana <- read.csv("../../data/ghana.csv") # a real trial
led <- subset(ghana, arm == "nurses")
centre <- led[!duplicated(led$centre), ]
# who was missed, centre by centre
missed <- tapply(is.na(led$sbp_12), led$centre, sum)
range(centre$nurses)
```

    [1]  15 180

``` r
sum(centre$doctors == 0)
```

    [1] 7

``` r
max(missed)
```

    [1] 7

{{% /lectures/code %}}

## Look before you start

Researchers keep a long list of what else can matter, the **Consolidated
Framework for Implementation Research**, or CFIR.[^6] We search its five
drawers before the start.

{{% lectures/table %}}
<div class="table-scroll">

| Drawer | Ask | In our district (invented) |
|:-----------------------|:-----------------------|:-----------------------|
| The thing itself | Can it be adapted? | Five links to complete |
| The world outside | Do laws and money allow it? | "No line is included for home visits." |
| The place | Are there people, time, supplies? | "I have a plan on the wall and nobody to send." |
| The people | Who does it, who gets it, who leads? | "People open the door for me because they know my mother." |
| The way in | Who is asked, what is tried first? | "We were told about the plan after it was signed." |

</div>
<!--slot-->
The five parts of CFIR, in our words.
{{% /lectures/table %}}

## Count the people, not the forms

A nurse says, "They count the forms and not the people." An official says, "If the numbers are bad we are asked why. So the numbers are good."

{{% lectures/table %}}
<div class="table-scroll">

| Watch         | For our visits                                     |
|:--------------|:---------------------------------------------------|
| What goes in  | Days set aside, volunteers paid, cuffs that work   |
| The steps     | Doors found, people at home, visits made           |
| The result    | Measured, followed up, pressure lower              |
| The harm      | People sent home from the queue, numbers made good |
| Who is missed | Far houses, people on no list                      |

</div>
<!--slot-->
Five things to watch.
{{% /lectures/table %}}

A result alone does not say why it came. A **process evaluation** asks what was
done, by what route it worked, and what around it helped or hindered.[^7]
Give the counts back to those who made them, which is
[audit and feedback](/lectures/digital-health/learning/). Count the missed too:
in the Ghana data, up to 7 patients of one centre had no reading
after a year.

## Start small, and say when to stop

The director says, "All 72, on Monday." The health officer says, "Eight." Which
eight?

The eight nearest the capital would report a middle figure of
71 in 100, where all 72 give
56. Put hard places in the pilot, and widen
[in waves](/lectures/digital-health/scale/).

Write the stopping rule before the first visit, with the
[signposts and triggers](/lectures/health-systems/robust/) of the plan. Our
proposal: widen only if, in three centres of four, half the owed visits reach
somebody and no more than one extra person a day is sent home. In the simulated
year 30 of 72 centres pass both, short of 54. We would change
something, such as the visits owed where queues are long, and try again.

The adviser now knows what it takes, in about thirty pages. Upstairs they have
ten minutes. The last link of this chain ends at a desk: [Two Pages for the Minister](/lectures/health-systems/brief/).

{{% lectures/code %}}

``` r
near <- places$reached[order(places$km)[1:8]]
passes <- places$reached >= 0.5 & places$extra <= 1
c(near_eight = median(near), all = median(places$reached),
  centres_passing = sum(passes))
```

         near_eight             all centres_passing 
          0.7133333       0.5562500      30.0000000 

{{% /lectures/code %}}

[^1]: Gilson L. Lipsky's Street Level Bureaucracy. In: Page E, Lodge M,
    Balla S, eds. *Oxford Handbook of the Classics of Public Policy and
    Administration*. Oxford University Press; 2015. Author's version:
    <https://researchonline.lshtm.ac.uk/id/eprint/2305355>. It quotes Lipsky
    M, *Street-Level Bureaucracy*, 30th anniversary edition, 2010.

[^2]: Walker L, Gilson L. 'We are bitter but we are satisfied': nurses as
    street-level bureaucrats in South Africa. *Social Science & Medicine*.
    2004;59:1251-1261. <https://doi.org/10.1016/j.socscimed.2003.12.020>

[^3]: Skivington K, Matthews L, Simpson SA and others. A new framework for
    developing and evaluating complex interventions: update of Medical Research
    Council guidance. *BMJ*. 2021;374:n2061.
    <https://doi.org/10.1136/bmj.n2061>

[^4]: Bossert T. Analyzing the decentralization of health systems in
    developing countries: decision space, innovation and performance. *Social
    Science & Medicine*. 1998;47:1513-1527.
    <https://doi.org/10.1016/S0277-9536(98)00234-2>

[^5]: Ogedegbe G, Plange-Rhule J, Gyamfi J and others. Health insurance
    coverage with or without a nurse-led task shifting strategy for
    hypertension control: a pragmatic cluster randomized trial in Ghana. *PLoS
    Medicine*. 2018;15:e1002561. <https://doi.org/10.1371/journal.pmed.1002561>

[^6]: Damschroder LJ, Reardon CM, Widerquist MAO, Lowery J. The updated
    Consolidated Framework for Implementation Research based on user feedback.
    *Implementation Science*. 2022;17:75.
    <https://doi.org/10.1186/s13012-022-01245-0>

[^7]: Moore GF, Audrey S, Barker M and others. Process evaluation of complex
    interventions: Medical Research Council guidance. *BMJ*. 2015;350:h1258.
    <https://doi.org/10.1136/bmj.h1258>
