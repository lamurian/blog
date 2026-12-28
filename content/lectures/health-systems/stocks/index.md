---
title: Water in the Bath
description: >-
  A simulated province has 498 nurses, loses 41 a year and hires 35. We build a
  model from a bath, open a school that takes four years, halve the leaving, add
  a vicious circle, and see what a minister sees before the next election.
date: 2024-11-09T00:00:00.000Z
weight: 140
tags:
  - health-policy
  - simulation
  - r
math: true
aliases:
  - /lectures/health-system/stocks/
  - /lectures/health-system/stocks/slide/
params:
  kind: lecture
---


The minister wants a ribbon, a nursing school and a speech.

"One year after the ribbon," says the statistician, "there will be fewer nurses
than today."

"Because of the school?"

"No. With the school. It will look the same."

The adviser must put this on a desk upstairs, where nobody likes it. The
[last chapter](/lectures/health-systems/simulation/) sorted the kinds of model and
told us to start with the simplest thing that moves. Ours moves slowly. The
question is why a new nursing school changes nothing for years.

The province is invented. Its file of staff at 72 health centres is
**simulated**, made by a computer. At the end of 2023 it counts 498 nurses
in post. During that year 41 left and 35 were hired.

{{% lectures/code %}}

``` r
staff <- read.csv("../files/staff.csv")      # simulated
tasks <- read.csv("../files/tasks.csv")      # invented
today <- sum(staff$filled)                   # in post
left  <- sum(staff$left)                     # left in 2023
hired <- sum(staff$hired)                    # hired in 2023
share <- left / today                        # share who leave
# nurses needed: the sum of the chapter on the workforce
need <- sum(staff$visits) * sum(tasks$share * tasks$minutes) *
  300 * 1.25 / (60 * 220 * 7)
c(today = today, left = left, hired = hired, need = round(need))
```

    today  left hired  need 
      498    41    35   465 

``` r
# SIMULATED, step by step. The school and the rules are ours.
nurses <- function(school = 0, leave = share, circle = 0,
                   hires = hired, years = 20, dt = 1) {
  steps <- round(years / dt)
  wait <- round(4 / dt)               # four years of training
  leave <- rep_len(leave, steps)
  entry <- rep(school, steps)         # new students a year
  finish <- c(rep(0, wait), entry)[1:steps]
  post <- students <- numeric(steps + 1)
  post[1] <- today
  flow_in <- flow_out <- numeric(steps)
  for (i in 1:steps) {
    more_work <- max(0, today / post[i] - 1)
    flow_in[i] <- hires + finish[i]
    flow_out[i] <- post[i] * leave[i] * (1 + circle * more_work)
    post[i + 1] <- post[i] + (flow_in[i] - flow_out[i]) * dt
    students[i + 1] <- students[i] + (entry[i] - finish[i]) * dt
  }
  data.frame(year = 0:steps * dt, post, students,
             flow_in = c(flow_in, NA), flow_out = c(flow_out, NA))
}
```

``` r
size <- 35   # our school: 35 more students a year
plans <- list(
  "Carry on" = nurses(),
  "New school" = nurses(school = size),
  "Halve the leaving" = nurses(leave = share / 2),
  "Both" = nurses(school = size, leave = share / 2),
  "Half as many students" = nurses(school = -hired / 2))
level <- sapply(plans, function(p) p$post)
rownames(level) <- 0:20
at <- function(plan, year) level[year + 1, plan]
round(level[c(1, 2, 5, 6, 11, 21), ])
```

       Carry on New school Halve the leaving Both Half as many students
    0       498        498               498  498                   498
    1       492        492               512  512                   492
    4       477        477               553  553                   477
    5       473        508               565  600                   455
    10      456        627               619  808                   370
    20      438        756               698 1115                   279

``` r
short <- sum(level[, "Carry on"] >= need)   # first year below
ahead <- level[, "New school"] - level[, "Halve the leaving"]
over <- unname(which(ahead > 0)[1]) - 1
posts <- sum(staff$posts)
full <- unname(which(level[, "New school"] > posts)[1]) - 1
c(short = short, over = over, posts = posts, full = full)
```

    short  over posts  full 
        7    10   580     8 

{{% /lectures/code %}}

## The level says all is well

The director has a short answer. "We
[counted the work](/lectures/health-systems/workforce/). The centres need
about 465 nurses and we have 498. Build nothing."

The adviser asks what the count was a year ago. The records officer works
backwards: 498, minus the 35 who came, plus the 41 who went.
It was 504.

Think of a bath. The tap runs and the drain is open. The water stands at some
height, and only two things can change it. It rises when more comes in than goes
out, and falls when more goes out than comes in. Looking at the height tells you
nothing about either.

The height is a **stock**: a number of things at one moment, here nurses in post.
The tap and the drain are **flows**: things per year, here nurses hired and nurses
leaving. A nursing school adds a second bath higher up, the students in training,
which empties into ours.

<figure id="fig-bath">
<img src="figures/fig-bath-1.svg" alt="From top to bottom: a tap marked 35 students a year fills a box, students in training. A second tap, finish after 4 years, leads to a box, 498 nurses in post. From the side a tap marked hired now, 35 a year, also fills that box. Below it a tap marked leave, 41 a year, leads to gone." loading="lazy">
<figcaption>Figure 1: The model as a drawing. Boxes hold people (stocks); arrows with a round tap move them (flows). Counts from the simulated staff file; the school and its size are ours.</figcaption>
</figure>

"So a full bath can be emptying," says the health officer. It can. This is where
most people slip, and not only directors. Linda Booth Sweeney and John Sterman
gave students at the business school of the Massachusetts Institute of Technology
(MIT) the flows into and out of a bath, or of a bank account, and asked them to
draw the level. On the easier of two tasks, one in five did not show it rising
while more came in than went out, and falling while more went out.[^1]

{{% lectures/code %}}

``` r
boxes <- data.frame(x = 3, y = c(7.6, 4.2),
  text = c("Students\nin training", "Nurses in post\n498"))
pipes <- data.frame(
  x = c(3, 3, 3, 9.6), xend = c(3, 3, 3, 5.3),
  y = c(10.2, 6.8, 3.4, 4.2), yend = c(8.45, 5.05, 1.4, 4.2))
taps <- data.frame(x = c(3, 3, 3, 7.4), y = c(9.4, 5.95, 2.4, 4.2))
words <- data.frame(x = c(3.6, 3.6, 3.6, 7.4), y = c(9.4, 5.95,
  2.4, 5.3), side = c(0, 0, 0, 0.5),
  text = c("our new school:\n35 students a year",
           "finish after\n4 years", "leave:\n41 a year",
           "hired now:\n35 a year"))
ggplot(boxes) +
  geom_segment(data = pipes, aes(x, y, xend = xend, yend = yend),
    colour = "#484d54", linewidth = 1.1,
    arrow = arrow(length = unit(0.28, "cm"), type = "closed")) +
  geom_point(data = taps, aes(x, y), shape = 21, size = 6,
             fill = "#fafaf8", stroke = 1.4, colour = "#8a4b00") +
  geom_rect(aes(xmin = x - 2.2, xmax = x + 2.2,
                ymin = y - 0.8, ymax = y + 0.8),
            fill = "#e4f0f1", colour = "#0f7981", linewidth = 1) +
  geom_text(aes(x, y, label = text), lineheight = 0.95) +
  geom_text(data = words, aes(x, y, label = text, hjust = side),
            lineheight = 0.95) +
  annotate("text", x = 3, y = 0.9, label = "gone") +
  coord_cartesian(xlim = c(0, 10), ylim = c(0.4, 10.4),
                  expand = FALSE) +
  theme(axis.text = element_blank(), axis.title = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Three years by hand

Suppose nothing changes. The schools there are keep giving 35 new nurses a
year. Of those in post, the same share leaves as in 2023,
41 in 498, about 8.2 in 100.

{{% lectures/walkthrough id="1" %}}
How many nurses are left after three years?
<!--slot-->

1.  Year 1 starts with 498. Add those hired, take away those who leave.

    498 + 35 − 41 = 492

2.  Year 2 starts with 492. There are fewer to lose, so slightly
    fewer leave.

    492 × 41 / 498 = 40.5 leave

    492 + 35 − 40.5 = 486.5

3.  Year 3 goes the same way.

    486.5 × 41 / 498 = 40.1 leave

    486.5 + 35 − 40.1 = 481.4

{{% lectures/result %}}

Three years take the province from 498 to about 481, with
nobody doing anything wrong. A decimal of a nurse is an average.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

As a table, each year begins where the one before ended.

{{% lectures/table %}}
<div class="table-scroll">

| Year | At the start | Leave | At the end |
|-----:|-------------:|------:|-----------:|
|    1 |        498.0 |  41.0 |      492.0 |
|    2 |        492.0 |  40.5 |      486.5 |
|    3 |        486.5 |  40.1 |      481.4 |

</div>
<!--slot-->
Simulated: 35 are hired each year.
{{% /lectures/table %}}

The fall gets smaller each year, because a smaller team has fewer people to lose.
It would end where the 35 who come equal those who go, at about
425 nurses. That is below the 465 needed. The
province crosses that line in year 7.

This way of modelling, with stocks, flows and loops between them, is **system
dynamics**. Jay Forrester, a computer pioneer, developed it at MIT from the
mid-1950s.[^2] John Sterman, one of its best-known users, has written that
people's intuitive grasp of stocks and flows is poor.[^3]

Before anybody believes our bath, the statistician wants three checks. If as many
come as go, 41 of each, does it stand still? It does, at 498 for
twenty years. Are people conserved, so that the start, plus all who came, minus
all who went, gives the end? They are. And does the answer hang on counting once
a year? Counted month by month, year 20 moves by about one nurse, and by at most
8 in the plans we try below.

{{% lectures/deeper %}}
Smaller steps, and steps far too big
<!--slot-->

Our model takes the flows as they are at the start of a step, pretends that they
hold for the whole step, and moves the level. Then it looks again. This is
**Euler's method**. The smaller the step, the closer it comes to a level that
changes all the time.

The nurses in this model can also be written down exactly, for carry on:

$$N(t) = 425 + (498 - 425)\, e^{-0.0823\, t}$$

After 20 years that gives about 439, against 438 with
yearly steps. Now take a step of 15 years. The level jumps from 498 to
408, below 425, which the true curve never
crosses. With steps of 25 years it swings wider each time:
498, 348, 507, 339, 517. A step must be short beside the times
in the model, here four years of training and about twelve years in post.

One choice is ours too. We set the 41 who left against the 498 in post
at the end of 2023. Against the 504 at its start, the share
is a little smaller and the resting level 430
rather than 425.

{{% lectures/code %}}

``` r
end <- function(dt) tail(nurses(dt = dt)$post, 1)
exact <- hired / share + (today - hired / share) *
  exp(-share * 20)
round(c(year = end(1), month = end(1 / 12), day = end(1 / 365),
        exact = exact), 1)
```

     year month   day exact 
    438.2 439.1 439.2 439.2 

``` r
big <- nurses(years = 60, dt = 15)$post
huge <- nurses(years = 100, dt = 25)$post
round(big)
```

    [1] 498 408 429 424 425

``` r
round(huge)
```

    [1] 498 348 507 339 517

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
three <- head(plans[["Carry on"]], 3)
y <- data.frame(year = 1:3, start = three$post,
                came = three$flow_in, went = three$flow_out)
y$end <- y$start + y$came - y$went
round(y, 1)
```

      year start came went   end
    1    1 498.0   35 41.0 492.0
    2    2 492.0   35 40.5 486.5
    3    3 486.5   35 40.1 481.4

``` r
still <- nurses(hires = left)
range(still$post)
```

    [1] 498 498

``` r
p <- plans[["Both"]]
c(end = tail(p$post, 1),
  summed = today + sum(p$flow_in - p$flow_out, na.rm = TRUE))
```

         end   summed 
    1114.571 1114.571 

``` r
# students: entered = still in training + finished
c(entered = 20 * size,
  accounted = tail(p$students, 1) + 16 * size)
```

      entered accounted 
          700       700 

``` r
monthly <- c(
  tail(nurses(dt = 1 / 12)$post, 1),
  tail(nurses(school = size, dt = 1 / 12)$post, 1),
  tail(nurses(leave = share / 2, dt = 1 / 12)$post, 1),
  tail(nurses(school = size, leave = share / 2,
              dt = 1 / 12)$post, 1))
off <- max(abs(monthly - level[21, 1:4]))
round(off, 1)
```

    [1] 8

{{% lectures/then %}}
Smaller steps, and steps far too big
{{% /lectures/then %}}
{{% /lectures/code %}}

## Nothing for four years

Now the ribbon. Our school takes 35 more students every year, as many as the
province hires now. Its size is **ours**, and so is the generosity: every student
finishes and takes a post. Training takes four years, so the first of them start
work in year 5. Such a wait between an action and its effect is a **delay**. Here
it is made of people: from year 4 on, 140
students sit in the upper bath.

The director now does a sum. "35 a year from year 5 makes
560 by year 20. So we end with 1,058." The model
says 756. The director added a flow as if nobody ever
left. A fuller bath drains faster.

<figure id="fig-school">
<img src="figures/fig-school-1.svg" alt="Two panels over 20 years. Above, nurses a year: hired is flat at 35 for four years and then jumps to 70; leavers start at 41, dip, and rise to about 61. Below, nurses in post: with the school the line follows carry on downwards until year 4, then climbs to about 756, while carry on sinks to about 438." loading="lazy">
<figcaption>Figure 2: Simulated, with our school of 35 students a year. The inflow doubles at once when the first class finishes; the level follows slowly, and only while more come than go.</figcaption>
</figure>

For four years the two lines in the lower half of <a href="#fig-school" class="quarto-xref">Figure 2</a> are one line. A year
after the ribbon the province has 492 nurses, six fewer
than before.

{{% lectures/keynumber %}}
0
<!--slot-->

nurses is what our school has added to the province four years after it opens,
in this model.

{{% /lectures/keynumber %}}

"Then the school has failed," says the director, in year 4. It has done nothing
yet, which is another matter.

{{% lectures/code %}}

``` r
s <- plans[["New school"]]
flat <- function(x) c(x[1:20], x[20])
what <- c("Nurses a year", "Nurses in post")
lines <- rbind(
  data.frame(year = 0:20, n = flat(s$flow_in), line = "come",
             panel = what[1]),
  data.frame(year = 0:20, n = flat(s$flow_out), line = "leave",
             panel = what[1]),
  data.frame(year = 0:20, n = s$post, line = "school",
             panel = what[2]),
  data.frame(year = 0:20, n = level[, "Carry on"],
             line = "carry on", panel = what[2]))
lines$panel <- factor(lines$panel, what)
tags <- data.frame(
  panel = factor(what[c(1, 1, 2, 2)], what),
  year = c(12, 14, 13, 14), n = c(77, 47, 735, 400),
  line = c("come", "leave", "school", "carry on"),
  text = c("come in", "leave", "with the school", "carry on"))
ggplot(lines, aes(year, n, colour = line, linetype = line)) +
  geom_vline(xintercept = 4, colour = "#8b9098",
             linetype = "dotted", linewidth = 0.9) +
  geom_step(data = lines[lines$panel == what[1], ],
            linewidth = 1.1) +
  geom_line(data = lines[lines$panel == what[2], ],
            linewidth = 1.1) +
  geom_text(data = tags, aes(label = text)) +
  facet_wrap(~panel, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = c(come = "#0f7981",
    leave = "#8a4b00", school = "#0f7981",
    "carry on" = "#8a4b00")) +
  scale_linetype_manual(values = c(come = "solid",
    leave = "longdash", school = "solid",
    "carry on" = "longdash")) +
  scale_x_continuous(breaks = c(0, 4, 10, 15, 20)) +
  labs(x = "Years from the end of 2023", y = NULL) +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## Or keep the ones you have

The health officer would rather plug the drain. Halve the leaving, so that
4.1 in 100 go each year instead of 8.2.
We let it happen at once, which flatters the plan. Nobody sells a halving. For
keeping nurses in rural places, a World Health Organization guideline asks for a
bundle that includes pay, housing and a way up, and rates the certainty of the
evidence for most of its advice as low.[^4] The
[workforce chapter](/lectures/health-systems/workforce/) went through it.

<figure id="fig-four">
<img src="figures/fig-four-1.svg" alt="Four lines over 20 years, all from 498. Carry on sinks to about 438, crossing the dotted need line of 465 around year 7. The school sinks with it for four years, then climbs to about 756. Halving the leaving climbs from the start, to about 698; the school passes it around year 10. Both together climb to about 1,115." loading="lazy">
<figcaption>Figure 3: Simulated nurses in post under four plans. The school’s size and the halving are ours. The shaded years are one term of four; the dotted line is the need.</figcaption>
</figure>

In <a href="#fig-four" class="quarto-xref">Figure 3</a> halving helps from the first year. The school starts late, climbs
more steeply, and passes it in year 10. To see why, ask where each plan
would come to rest.

{{% lectures/walkthrough id="2" %}}
Where does each plan come to rest?
<!--slot-->

1.  The water stands still when as many come as go. A nurse now stays, on
    average, this long.

    498 / 41 = 12.1 years

2.  A stock at rest is what comes in each year times the years each one stays.
    Carry on:

    35 × 498 / 41 = 425 nurses

3.  The school doubles what comes in.

    70 × 498 / 41 = 850 nurses

4.  Halving the leaving doubles the years.

    35 × 498 / 20.5 = 850 nurses

{{% lectures/result %}}

Twice the students and half the leaving lead to the same place, about
850. Both together lead to 1,700.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\frac{dN}{dt} = h - sN$$

$$N^{*} = \frac{h}{s}$$

\(N\) is nurses in post, \(h\) those who come in a year, \(s\) the share who leave
in a year. The first line says how fast \(N\) changes. \(N^{*}\) is where it
rests.

{{% /lectures/formula %}}
{{% /lectures/walkthrough %}}

So in the very long run it is a tie. On the way there it is not, because the two
move at different speeds. With the school, half the remaining gap closes in about
8 years. With fewer leaving it takes about 17.

{{% lectures/table %}}
<div class="table-scroll">

| Plan              | Year 4 | Year 10 | Year 20 |
|:------------------|-------:|--------:|--------:|
| Carry on          |    477 |     456 |     438 |
| New school        |    477 |     627 |     756 |
| Halve the leaving |    553 |     619 |     698 |
| Both              |    553 |     808 |   1,115 |

</div>
<!--slot-->
Simulated: nurses in post.
{{% /lectures/table %}}

Which helps sooner? Halving. Which helps more? That depends on how long you look.
At year 20 the school is ahead. Add up every year's nurses over the twenty, and
the school has 12,431 nurse-years against
12,340, as good as level. And the plans are not rivals: a
school alone pours into a leaking bath.

Nor need a school be so big. To come to rest at the need takes 39 new
nurses a year, only 4 more than now. We made ours large so that
the delay is easy to see.

{{% lectures/deeper %}}
A halving that takes four years
<!--slot-->

Suppose the leaving falls in four equal steps, reaching half in year 4.

At year 4 there are 525 nurses, not
553, and the school catches up in year
8 instead of year 10. A halving also needs time to arrive, and
we do not know how much.

{{% lectures/code %}}

``` r
ease <- share * (1 - 0.5 * pmin(1:20 / 4, 1))
slow <- nurses(leave = ease)$post
round(slow[c(5, 11, 21)])
```

    [1] 525 597 684

``` r
slow_over <- unname(which(level[, "New school"] > slow)[1]) - 1
slow_over
```

    [1] 8

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Nobody knows what would deliver a halving, or how fast. The box shows what
slowness alone would cost it.

{{% lectures/code %}}

``` r
four <- names(plans)[1:4]
long <- data.frame(year = rep(0:20, 4), n = c(level[, 1:4]),
                   plan = factor(rep(four, each = 21), four))
ends <- data.frame(year = 20.5, n = level[21, 1:4],
  plan = factor(four, four),
  text = c("carry on", "school", "halve\nleaving", "both"))
ends$n <- ends$n + c(0, 25, -30, 0)
looks <- c("#484d54", "#0f7981", "#8a4b00", "#5b4a8a")
ggplot(long, aes(year, n, colour = plan, linetype = plan)) +
  annotate("rect", xmin = 0, xmax = 4, ymin = -Inf, ymax = Inf,
           fill = "#d5d8dc", alpha = 0.45) +
  geom_hline(yintercept = need, linetype = "dotted",
             colour = "#161c26", linewidth = 0.8) +
  geom_line(linewidth = 1.1) +
  geom_text(data = ends, aes(label = text), hjust = 0,
            lineheight = 0.9) +
  annotate("text", x = 0.3, y = 360, hjust = 0,
           label = "need:\ndotted", lineheight = 0.9) +
  scale_colour_manual(values = looks) +
  scale_linetype_manual(values = c("longdash", "solid",
                                   "dotdash", "solid")) +
  scale_x_continuous(breaks = c(0, 4, 10, 15, 20),
                     limits = c(0, 25)) +
  scale_y_continuous(limits = c(300, 1150),
                     breaks = c(400, 600, 800, 1000)) +
  labs(x = "Years from the end of 2023", y = "Nurses in post") +
  theme(legend.position = "none")
```

``` r
rest <- c(hired, hired + size) / share
rest <- c(rest, hired / (share / 2), (hired + size) / (share / 2))
names(rest) <- names(plans)[1:4]
cbind(nurses = round(rest))
```

                      nurses
    Carry on             425
    New school           850
    Halve the leaving    850
    Both                1700

``` r
stay <- c(now = 1 / share, halved = 2 / share)
half <- log(2) * stay   # years to close half the gap
round(rbind(stay, half), 1)
```

          now halved
    stay 12.1   24.3
    half  8.4   16.8

``` r
enough <- ceiling(need * share)  # hires a year to rest at need
c(enough = enough, more = enough - hired)
```

    enough   more 
        39      4 

{{% lectures/then %}}
A halving that takes four years
{{% /lectures/then %}}
{{% /lectures/code %}}

## More work, more leaving

The doctor has been waiting. "When there are fewer of us, each does more, and then
more of us go." That is the vicious circle from
[The Cure That Filled the Queue](/lectures/health-systems/feedback/): a
reinforcing loop.

We add one rule, and its strength is **ours**, since our file cannot show it. A
tenth more work for each nurse than today brings a tenth more leaving for each.
With less work than today, leaving stays as it is.

<figure id="fig-circle">
<img src="figures/fig-circle-1.svg" alt="Three falling lines over 20 years, from 498. Without the circle the line bends and levels, ending near 438. With the circle it is straight and ends at 378. With one twice as strong it bends downwards, ever steeper, and ends near 216." loading="lazy">
<figcaption>Figure 4: Simulated. Carry on as now, with three strengths of the vicious circle, all ours.</figcaption>
</figure>

With our rule, fewer nurses no longer means fewer leavers. Each one left is
likelier to go, and 41 go every year however small the team gets. In <a href="#fig-circle" class="quarto-xref">Figure 4</a>
the fall becomes a straight line with no resting place, down to
378 in year 20. Make the circle twice as strong and it ends
near 216.

With the school the circle changes little, 755 in year 20
instead of 756. In the four years of waiting it takes
only 3 nurses more. Then the
graduates lift the count above today's, where our rule no longer bites.

{{% lectures/code %}}

``` r
circles <- sapply(c(none = 0, mild = 1, strong = 2),
  function(k) nurses(circle = k)$post)
rownames(circles) <- 0:20
round(circles[c(5, 11, 21), ])
```

       none mild strong
    4   477  474    471
    10  456  438    410
    20  438  378    216

``` r
with_school <- nurses(school = size, circle = 1)$post
round(with_school[c(5, 11, 21)])
```

    [1] 474 624 755

``` r
kinds <- c("no circle", "circle", "twice as strong")
ring <- data.frame(year = rep(0:20, 3), n = c(circles),
                   kind = factor(rep(kinds, each = 21), kinds))
ggplot(ring, aes(year, n, colour = kind, linetype = kind)) +
  geom_line(linewidth = 1.1) +
  annotate("text", x = c(20, 20, 12), y = c(468, 352, 270),
           hjust = c(1, 1, 1), label = kinds,
           colour = c("#484d54", "#0f7981", "#8a4b00")) +
  scale_colour_manual(values = c("#484d54", "#0f7981", "#8a4b00")) +
  scale_linetype_manual(values = c("longdash", "solid",
                                   "dotdash")) +
  scale_x_continuous(breaks = c(0, 4, 10, 15, 20)) +
  scale_y_continuous(limits = c(200, 500)) +
  labs(x = "Years from the end of 2023", y = "Nurses in post") +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## What the minister sees

The minister has four years. In those years the school costs money and adds
nobody. Halving the leaving, if it could be done at once, would show
553 nurses against 477.

Now turn it round. Suppose the director saves money by taking half as many
students into the schools there are.

For four years the count of nurses is the same, to the last decimal, as if nothing
had been done. The saving shows in the first budget. In year 10 the province has
370 nurses instead of 456, and that is
somebody else's speech.

A delay makes a good decision look like a failure and a bad one look like a
success. Forrester warned of this in 1971: policies that bring long-run
improvement "may initially depress behavior of a system".[^5] Our school
is a mild case, since it only fails to stop a fall that was coming anyway.

{{% lectures/takeaway %}}

While the delay lasts, judge a decision by the flows it has changed, and say
beforehand in which year the level should turn.

{{% /lectures/takeaway %}}

So the adviser's page gets a second line under the school: students entered,
students finished, nurses who took a post, counted every year.

{{% lectures/code %}}

``` r
cut <- plans[["Half as many students"]]$post
round(rbind(carry_on = level[c(2, 3, 4, 5, 11), "Carry on"],
            cut = cut[c(2, 3, 4, 5, 11)]))
```

               1   2   3   4  10
    carry_on 492 486 481 477 456
    cut      492 486 481 477 370

{{% /lectures/code %}}

## What a bath cannot see

A stock is a number. It does not know **who** the nurses are. Our
498 were already in the wrong places, and a province total can rise while
the far centres lose people. Every nurse in the water has the same chance of
leaving, young or old, near or far.
[Models that follow persons one at a time](/lectures/health-systems/microsimulation/)
do that job.

It also knows nothing of **chance**. 41 and 35 are one year's counts.
Had 37 left instead of 41, the level would
never fall below the need.

And it has no posts and no money. The centres have 580 posts, and our
school fills the province past that number in year 8. Nurses follow posts,
and [posts follow money](/lectures/health-systems/money/). A graduate without a
post does not show up in a clinic.

{{% lectures/deeper %}}
What chance alone would do
<!--slot-->

The same rates, but each nurse leaves or stays by lot, and hiring varies around
35. We run it 2,000 times.

With nothing changed, nine runs in ten end year 4 between
452 and 501 nurses, and year 20 between
403 and 472. This is only the luck of who
goes. That the rates themselves may be wrong comes on top.

{{% lectures/code %}}

``` r
set.seed(1409)
one <- function() {
  n <- today
  path <- numeric(20)
  for (t in 1:20) {
    n <- n - rbinom(1, n, share) + rpois(1, hired)
    path[t] <- n
  }
  path
}
runs <- replicate(2000, one())
range90 <- apply(runs[c(4, 20), ], 1, quantile, c(0.05, 0.95))
round(range90)
```

        [,1] [,2]
    5%   452  403
    95%  501  472

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The adviser's line for upstairs is now written. Keep the nurses there are and
train more, as many as the work and the posts can take, and do not expect the
school to show before year 5. Nobody upstairs has said yes.

That was years. The health officer is thinking of one morning, at one of our
health centres, where thirty people stand at a closed door and it is raining. That
is [The Eight O'Clock Queue](/lectures/health-systems/queues/).

[^1]: Booth Sweeney L, Sterman JD. Bathtub dynamics: initial results of a
    systems thinking inventory. *System Dynamics Review*. 2000;16:249-286.
    <https://doi.org/10.1002/sdr.198>. The one in five is from the
    conference version of 2000, <https://proceedings.systemdynamics.org/2000/PDFs/sweeney4.pdf>

[^2]: Homer JB, Hirsch GB. System dynamics modeling for public health:
    background and opportunities. *American Journal of Public Health*.
    2006;96:452-458. <https://doi.org/10.2105/AJPH.2005.062059>

[^3]: Sterman JD. Learning from evidence in a complex world. *American
    Journal of Public Health*. 2006;96:505-514.
    <https://doi.org/10.2105/AJPH.2005.066043>

[^4]: World Health Organization (2021). *WHO Guideline on Health Workforce
    Development, Attraction, Recruitment and Retention in Rural and Remote
    Areas*. <https://www.who.int/publications/i/item/9789240024229>

[^5]: Forrester JW. Counterintuitive behavior of social systems.
    *Technology Review*, January 1971; text as updated in 1995.
    <https://ocw.mit.edu/courses/15-988-system-dynamics-self-study-fall-1998-spring-1999/behavior.pdf>
