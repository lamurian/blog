---
title: The Cure That Filled the Queue
description: >-
  An invented health centre opens evening clinics, and by May its queue is back.
  Draw the loops by hand, simulate a queue, a swinging roster and a team of
  nurses that shrinks, and pick up one habit: ask "and then?".
date: 2024-06-08T00:00:00.000Z
weight: 60
tags:
  - health-policy
  - simulation
  - r
math: true
aliases:
  - /lectures/health-system/feedback/
  - /lectures/health-system/feedback/slide/
params:
  kind: lecture
---


"Three evenings a week," says the director. "Paid for, staffed, open since
January."

It was for the queue. On the first of January one health centre in our invented
district had 800 people waiting for an appointment, most of them about their
blood pressure. Now it is May, and there are more than 800.

"People are using the evenings for anything," says the director. "Open a fourth,"
says the health officer. The records officer has counted again, in case.

The adviser still owes upstairs an answer to
[the ministry's call](/lectures/health-systems/whole/) for one thing to spend
US\$ 60,000 a year on, and wants you to find out why a paid-for fix left the queue longer. The centre and its
people are invented, and every queue here is **simulated** by computer from rules
we wrote down.

## The plan was a straight line

The director's plan fits on the back of a letter. The centre saw 200 people a
week, so 800 waiting meant a wait of four weeks. The evenings see 40 more a week.
Forty a week clears 800 in twenty weeks, and by late May the queue is gone.

The adviser draws it as arrows from cause to effect. A **plus**
means that the two move the same way: more evening hours, more people seen. A
**minus** means that they move opposite ways, as when more people seen leaves
fewer waiting. Neither sign says whether the change is good or bad.

<figure id="fig-line">
<img src="figures/fig-line-1.svg" alt="Three boxes in a row. Evening clinics points to People seen with a plus sign. People seen points to Queue with a minus sign." loading="lazy">
<figcaption>Figure 1: The invented centre’s plan: two arrows, and the story ends at the queue.</figcaption>
</figure>

The sum is right. Its fault is that the line stops at the queue, as if nobody
outside the clinic could see how long it is.

{{% lectures/code %}}

``` r
plan <- data.frame(x = c(1.4, 5, 8.8), y = 1,
  text = c("Evening\nclinics", "People\nseen", "Queue"))
draw(plan,
     list(bend(c(2.6, 1), c(4, 1)), bend(c(6, 1), c(7.9, 1))),
     data.frame(x = c(3.2, 6.9), y = 1.55, sign = c("+", "\u2212")),
     ylim = c(0.2, 2))
```

{{% /lectures/code %}}

## The arrow comes back

"And then?" says the doctor.

Then the wait is shorter, and somebody hears of it. The district has people who
need a visit and do not book one, like many in
[The Leaking Pipe](/lectures/health-systems/coverage/). An appointment a month off
is little use to somebody who cannot tell which mornings will be free. Word goes
round at the market that the centre is quick now, and more of them book. They are
not misusing anything.

So the queue decides the wait, the wait decides who books, and who books decides
the queue. The effect has come back as a cause. A drawing that shows this is a
**causal loop diagram**, in which things that can go up or down are joined by
signed arrows that close into a ring.

<figure id="fig-loop">
<img src="figures/fig-loop-1.svg" alt="A loop of three boxes. Queue points to Weeks of wait with a plus sign. Weeks of wait points to People who book with a minus sign, crossed by two short strokes for delay. People who book points back to Queue with a plus sign. Evening clinics points into Queue with a minus sign. In the middle are the words balancing loop." loading="lazy">
<figcaption>Figure 2: The invented queue with the arrow followed round. The two strokes mark a delay: news of a shorter wait takes weeks to travel.</figcaption>
</figure>

To read a loop, push one box and walk round.

{{% lectures/walkthrough id="1" %}}
Does this loop push back, or push on?
<!--slot-->

1.  Let the queue grow. That means more weeks of waiting, so the arrow is a plus.

2.  News of the longer wait gets round and fewer people book, so this is a minus.

3.  Fewer bookings make the queue shorter than it would have been, and this arrow
    is a plus.

4.  We began with a longer queue and came back with a push to shorten it. On the
    way we passed one minus sign.

{{% lectures/result %}}

The loop pushes against the change that started it, so it is a **balancing**
loop. An odd number of minuses balances. An even number, or none, reinforces.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

A balancing loop seeks a level, as a thermostat does. The level here is the wait
that people will put up with. The evenings push on the queue from outside, and
the ring pushes back.

{{% lectures/code %}}

``` r
queue_boxes <- data.frame(
  x = c(5.4, 8.2, 2.1, 1.3), y = c(5.6, 1.4, 1.4, 5.6),
  text = c("Queue", "Weeks\nof wait", "People\nwho book",
           "Evening\nclinics"))
queue_arrows <- list(
  bend(c(6.4, 5.55), c(8.4, 2.2), c(8.7, 4.9)),
  bend(c(7.2, 1.1), c(3.3, 1.1), c(5.2, 0.2)),
  bend(c(2, 2.2), c(4.4, 5.2), c(2.2, 4.3)),
  bend(c(2.45, 5.6), c(4.5, 5.6)))
queue_signs <- data.frame(x = c(8.9, 3.7, 3.9, 3.9),
  y = c(3, 1.35, 4.05, 6.1), sign = c("+", "\u2212", "+", "\u2212"))
draw(queue_boxes, queue_arrows, queue_signs, delay = 2,
     words = data.frame(x = 5.5, y = 3, text = "balancing\nloop"))
```

{{% /lectures/code %}}

## In May the queue is back

A drawing cannot say how far the queue comes back, so we give the arrows numbers,
all invented.
Each week of waiting less than four, as people hear it, brings 80 more bookings a
week on top of the old 200. The news sinks in over about six weeks.

<figure id="fig-return">
<img src="figures/fig-return-1.svg" alt="People waiting over 52 weeks, both lines starting at 800. The dashed planned line falls straight to zero at week 20. The solid line dips to about 700 around week 5, climbs past 800 to about 900 around week 18, and settles near 840, a little above the starting level." loading="lazy">
<figcaption>Figure 3: Simulated. The queue after the evening clinics open: as planned if nobody new books, and as it goes when the news of a shorter wait travels.</figcaption>
</figure>

In <a href="#fig-return" class="quarto-xref">Figure 3</a> the queue first does what the director planned and falls to
693 by week 5. That is February, and somebody makes a
speech. Then the news catches up. The queue passes 800, reaches 907 in week
18, early in May, and settles near 840. It
overshoots because people still act on news of a short wait after the wait has
grown again.

{{% lectures/keynumber %}}
40
<!--slot-->

more people are seen every week than before, in a centre whose queue is longer
than before.

{{% /lectures/keynumber %}}

"So the clinic failed," says the director. It is easy to read the figure that way,
and it is wrong. The 840 waiting are seen 240 a week,
so they wait 3.5 weeks and no longer four. The centre also gives
about 2,000 more visits in a year. The length of the queue on its own hid all of
that.

This has a name, **policy resistance**: in John Sterman's words, "the tendency for
interventions to be defeated by the system's response to the intervention
itself".[^1] One of the cases Sterman gives is the low-tar cigarette, which
smokers answered by smoking harder.

We chose a strong response. For planned hospital care in England, studies
suggest that a tenth off the wait brings only 1 or 2% more patients.[^2]
With a pull that weak our queue would melt away. So the loop does not promise that
a queue returns. It tells you to ask who is waiting outside it.

{{% lectures/takeaway %}}

The simulated centre sees 40 more people every week, and its queue still ends near
840, above the 800 of January, because the shorter wait
drew in people who had been staying away.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
Weaker pulls, and a check on the weekly steps
<!--slot-->

The pull is the number of extra weekly bookings for each week of waiting less.
The queue settles where bookings equal the 240 seen, so the wait there is
4 weeks minus 40 divided by the pull.

With no pull the queue is empty by week 20. A pull of 20, four times weaker
than ours, leaves 480 waiting about two weeks. A pull of 80
leaves 840.

A model that moves in steps can swing merely because its steps are too long. So
we work the same rules day by day.

The low becomes 709 instead of 693, the high
882 instead of 907, and the end is the same. The dip
and the overshoot belong to the delay. Their exact size depends a little on the
step.

{{% lectures/code %}}

``` r
ends <- sapply(c(none = 0, mild = 20, strong = 80), function(p)
  tail(evening(pull = p, weeks = 156), 1)$queue)
round(ends)
```

      none   mild strong 
         0    480    840 

``` r
fine <- evening(dt = 1 / 7)
round(c(low = min(fine$queue), high = max(fine$queue),
        end = tail(fine$queue, 1)))
```

     low high  end 
     709  882  842 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# SIMULATED, week by week, with invented numbers
evening <- function(pull = 80, spread = 6, dt = 1, weeks = 52) {
  n <- weeks / dt
  queue <- heard <- numeric(n + 1)
  queue[1] <- 800   # people waiting on 1 January
  heard[1] <- 4     # weeks of wait that people believe in
  for (i in 1:n) {
    book <- 200 + pull * (4 - heard[i])      # bookings a week
    seen <- 240                              # was 200
    queue[i + 1] <- max(0, queue[i] + (book - seen) * dt)
    wait <- queue[i] / 240
    heard[i + 1] <- heard[i] + (wait - heard[i]) * dt / spread
  }
  data.frame(week = 0:n * dt, queue = queue, wait = queue / 240)
}
happened <- evening()
planned <- evening(pull = 0)   # nobody new books
low <- happened[which.min(happened$queue), ]
high <- happened[which.max(happened$queue), ]
last <- happened[nrow(happened), ]
gone <- planned$week[which(planned$queue == 0)[1]]
```

``` r
both <- rbind(cbind(happened, line = "happened"),
              cbind(planned, line = "planned"))
ggplot(both, aes(week, queue, colour = line, linetype = line)) +
  geom_hline(yintercept = 800, linetype = "dotted",
             colour = "#484d54") +
  geom_line(linewidth = 1.1) +
  annotate("text", x = 29, y = 980, label = "what happened",
           colour = "#0f7981") +
  annotate("text", x = 19, y = 230, hjust = 0,
           label = "the plan", colour = "#8a4b00") +
  scale_colour_manual(values = c(happened = "#0f7981",
                                 planned = "#8a4b00")) +
  scale_linetype_manual(values = c(happened = "solid",
                                   planned = "longdash")) +
  scale_x_continuous(breaks = c(0, 13, 26, 39, 52)) +
  scale_y_continuous(limits = c(0, 1020)) +
  labs(x = "Weeks since 1 January", y = "People waiting") +
  theme(legend.position = "none")
```

{{% lectures/then %}}
Weaker pulls, and a check on the weekly steps
{{% /lectures/then %}}
{{% /lectures/code %}}

## The tap that is still cold

You turn the shower to hot, the water stays cold, you turn further, and then you
jump. The loop from your hand to your skin is balancing. The delay in the pipe
makes it swing.

The director now has a rule of their own for booking. In an ordinary month 400 people come to
the centre, 400 are seen and 100 are left waiting. Extra sessions must be booked
a month ahead. "Each month," says the director, "I book enough extra places to
clear whatever is over 100." A bad week at the end of January leaves 160.

{{% lectures/walkthrough id="2" %}}
What does the director's rule do in three months?
<!--slot-->

1.  **February.** Its sessions were fixed before the bad week, so 400 are seen.
    The queue stays put.

    160 + 400 − 400 = 160

2.  **March.** At the end of January the queue was 60 over, so March was booked
    with 60 extra places.

    160 + 400 − 460 = 100

3.  **April.** At the end of February the queue was still 60 over, so April got
    60 extra places too.

    100 + 400 − 460 = 40

{{% lectures/result %}}

The queue was back to normal in March, and in April the centre had staff waiting
for patients. The second 60 were booked for a problem already being solved.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
# SIMULATED, month by month: 400 come, 400 plus extra are seen
roster <- function(part = 1, count = FALSE, months = 24) {
  queue <- c(160, 160, numeric(months - 1))  # January, February
  extra <- numeric(months)    # extra places seen, by month
  for (m in 2:months) {
    gap <- queue[m - 1] - 100          # seen a month ago
    onway <- if (count) extra[m - 1] else 0
    extra[m] <- part * gap - onway     # booked for next month
    queue[m + 1] <- queue[m] - extra[m]
  }
  queue
}
whole <- roster()
half <- roster(part = 0.5)
counted <- roster(count = TRUE)
whole[1:7]
```

    [1] 160 160 100  40  40 100 160

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

In May the director sees 40, books fewer sessions, and soon there are
160 waiting again.

<figure id="fig-swing">
<img src="figures/fig-swing-1.svg" alt="Three panels of the queue over 24 months. Booking the whole gap each month, the queue swings between 160 and 40 again and again. Booking half the gap, it dips once to 85 and settles at 100. Booking the whole gap minus what is already booked, it drops from 160 to 100 in March and stays." loading="lazy">
<figcaption>Figure 4: Simulated. One bad week, three rules for booking. The dotted line is the usual queue of 100.</figcaption>
</figure>

Every sum was right, and yet in <a href="#fig-swing" class="quarto-xref">Figure 4</a> the queue never settles. Booking half
the gap calms it. Better still is to subtract what is already booked, and then the
trouble is over in March. Sterman writes that people in general go on correcting
after they have done enough, so that they overshoot and swing back. The cure is
to count what is already on the way before booking more.

{{% lectures/deeper %}}
Is the endless swing made by the monthly steps?
<!--slot-->

Partly by the monthly rhythm of booking. Counting patients week by week changes
nothing, as long as sessions are booked once a month. Suppose instead the director
could book every week, a quarter as much each time, still on a count four weeks
old.

The queue still swings past its target, but each swing is smaller than the last.
A delay makes the swing. How hard and how often you correct decides whether it
dies.

{{% lectures/code %}}

``` r
over <- c(0, 0, 0, 0, 60)          # queue above 100, by week
for (w in 5:104) over[w + 1] <- over[w] - over[w - 4] / 4
years <- split(over[5:104], rep(1:2, each = 50))
sapply(years, function(x) round(max(abs(x[-(1:10)]))))
```

     1  2 
    38  3 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
rules <- c("Book the whole gap", "Book half the gap",
           "Whole gap, less what is booked")
swing <- data.frame(month = rep(1:25, 3),
  queue = c(whole, half, counted),
  rule = factor(rep(rules, each = 25), rules))
ggplot(swing, aes(month, queue)) +
  geom_hline(yintercept = 100, linetype = "dotted",
             colour = "#484d54") +
  geom_line(linewidth = 1, colour = "#0f7981") +
  facet_wrap(~rule, ncol = 1) +
  scale_x_continuous(breaks = c(1, 7, 13, 19, 25),
    labels = c("Jan", "Jul", "Jan", "Jul", "Jan")) +
  scale_y_continuous(limits = c(30, 170),
                     breaks = c(40, 100, 160)) +
  labs(x = "End of month", y = "People waiting")
```

{{% lectures/then %}}
Is the endless swing made by the monthly steps?
{{% /lectures/then %}}
{{% /lectures/code %}}

## The loop that feeds itself

A larger centre has posts for 20 nurses, and the work of 20 nurses. When one
leaves, the work does not leave too.

<figure id="fig-nurses">
<img src="figures/fig-nurses-1.svg" alt="Three boxes. Nurses in post points to Work for each nurse with a minus sign. Work for each points to Nurses leaving with a plus sign. Nurses leaving points back to Nurses in post with a minus sign. These three are labelled reinforcing. A second, inner arrow goes from Nurses in post to Nurses leaving with a plus sign, labelled balancing." loading="lazy">
<figcaption>Figure 5: An invented centre. Two loops share these boxes. Around the outside there are two minuses: the change feeds itself. The inner arrow closes a smaller loop with one minus, which holds it back.</figcaption>
</figure>

Going round the outside, fewer nurses means more work for each, so more of them
leave, so fewer are in post. That path has two minuses, an even number, which
makes it a **reinforcing** loop. When it runs the wrong way people call it a
vicious circle. The inner arrow says that where fewer are left, fewer can leave,
and both loops run at once.

The arrow from work to leaving has some support. A large survey of hospital
nurses found more burnout and dissatisfaction where each nurse had more
patients.[^3] It looked at one moment only, and burnout is a step short of
leaving. The sizes in our simulation are invented. In a month, 1 nurse in 100
leaves at normal work. Each extra tenth of work adds 0.8 in 100, up to 6 in 100. The district can
hire 0.6 of a nurse a month, about seven a year, into empty posts.

{{% lectures/walkthrough id="3" %}}
One month at 16 nurses, and one at 13
<!--slot-->

1.  At 16 there is a quarter more work each. The risk of leaving in a month is
    1 + 0.8 × 2.5 = 3 in 100.

    16 × 0.03 = 0.48 leave

2.  The centre hires more than that.

    0.6 − 0.48 = 0.12 more nurses

3.  At 13 there is over half as much work again. The same rule gives a risk of
    5.3 in 100.

    13 × 0.053 = 0.69 leave

4.  Now hiring falls short.

    0.6 − 0.69 = −0.09 nurses

{{% lectures/result %}}

The same hiring rebuilds a team of 16 and cannot hold a team of 13.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

Carry on month after month, from four starting teams.

<figure id="fig-tipping">
<img src="figures/fig-tipping-1.svg" alt="Four lines over 60 months. The two starting above the dotted line near 14 nurses, at 16 and 15, climb back to 20. The two starting below it, at 14 and 13, sink and level off at 10." loading="lazy">
<figcaption>Figure 6: Simulated. Teams of 16, 15, 14 and 13 nurses over five years, with the same hiring. The dotted line is at 14.3 nurses.</figcaption>
</figure>

In <a href="#fig-tipping" class="quarto-xref">Figure 6</a> one nurse separates two futures. A level like this is a **tipping
point**. On one side of it the system repairs itself, and on the other it runs
further and further from repair. Here it lies near 14.3. Nothing in the
centre marks it, and a team of 15 would notice little difference from a team of
14 on an ordinary morning.

The fall ends at 10, half the posts, where the same hiring only replaces those
who go. Climbing back takes a push past the line, such as borrowed staff for a
while or less work for each. Those who left did nothing wrong.

{{% lectures/deeper %}}
Where the line comes from, and when there is none
<!--slot-->

The team holds still where leavers equal the 0.6 hired. While the risk is below
its cap, that happens at (1.6 − 0.6) / 0.07 = 14.3 nurses.

If extra work barely moved the risk, adding 0.05 in 100 for each tenth, the fewer
leavers in a small team would win, and every team would climb back to 20. A
reinforcing loop tips a system only when it is strong enough to beat the loops
against it. Worked day by day, the four teams end where they did month by month.

{{% lectures/code %}}

``` r
sapply(c(16, 13, 10), function(s)
  round(tail(nurses(s, harm = 0.005, months = 600), 1), 1))
```

    [1] 20 20 20

``` r
fine <- sapply(starts, function(s)
  tail(nurses(s, dt = 1 / 30), 1))
round(fine, 1)
```

    [1] 20.0 20.0 10.3 10.1

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
nurse_boxes <- data.frame(x = c(5, 8.2, 1.9), y = c(5.7, 1.3, 1.3),
  text = c("Nurses\nin post", "Work for\neach nurse",
           "Nurses\nleaving"))
nurse_arrows <- list(
  bend(c(6.2, 5.6), c(8.4, 2.1), c(8.9, 5)),
  bend(c(6.8, 1), c(3.2, 1), c(5, 0.2)),
  bend(c(1.1, 2.1), c(3.8, 6), c(0.2, 5.6)),
  bend(c(4.6, 5), c(2.9, 1.9), c(4.7, 2.8)))
nurse_signs <- data.frame(x = c(8.8, 3.6, 3.1, 3),
  y = c(3, 0.4, 6.3, 2.6), sign = c("\u2212", "+", "\u2212", "+"))
draw(nurse_boxes, nurse_arrows, nurse_signs,
     words = data.frame(x = c(6.2, 2.7), y = c(3.1, 4),
                        text = c("reinforcing", "balancing")),
     ylim = c(0, 6.8))
```

``` r
# SIMULATED, month by month: 20 posts, invented rates
nurses <- function(start, harm = 0.08, months = 60, dt = 1) {
  n <- months / dt
  staff <- numeric(n + 1)
  staff[1] <- start
  for (i in 1:n) {
    work <- 20 / staff[i]          # 1 when every post is filled
    risk <- min(0.06, 0.01 + harm * max(0, work - 1))
    change <- 0.6 - staff[i] * risk        # hired minus left
    staff[i + 1] <- min(20, staff[i] + change * dt)
  }
  staff
}
leave <- function(s) s * min(0.06, 0.01 + 0.08 * (20 / s - 1))
tip <- (0.08 * 20 - 0.6) / (0.08 - 0.01)
```

``` r
starts <- c(16, 15, 14, 13)
teams <- do.call(rbind, lapply(starts, function(s)
  data.frame(month = 0:60, staff = nurses(s), start = s)))
teams$way <- ifelse(teams$start > tip, "recovers", "collapses")
ggplot(teams, aes(month, staff, group = start, colour = way,
                  linetype = way)) +
  geom_hline(yintercept = tip, linetype = "dotted",
             colour = "#161c26", linewidth = 0.8) +
  geom_line(linewidth = 1) +
  annotate("text", x = 40, y = c(18.9, 9.4),
           label = c("back to 20", "down to 10"),
           colour = c("#0f7981", "#8a4b00")) +
  annotate("text", x = 60, y = tip + 0.6, hjust = 1,
           label = "tipping point") +
  scale_colour_manual(values = c(recovers = "#0f7981",
                                 collapses = "#8a4b00")) +
  scale_linetype_manual(values = c(recovers = "solid",
                                   collapses = "longdash")) +
  scale_x_continuous(breaks = 0:5 * 12) +
  scale_y_continuous(limits = c(9, 20.5), breaks = c(10, 14, 20)) +
  labs(x = "Months", y = "Nurses in post") +
  theme(legend.position = "none")
```

{{% lectures/then %}}
Where the line comes from, and when there is none
{{% /lectures/then %}}
{{% /lectures/code %}}

## The neighbour's recipe

"The next district opened evenings and its queue vanished," says the health
officer. Perhaps few people there had been staying away, so that the same fix met
a much weaker loop.

A health system is a **complex adaptive system**: many people and organisations,
each reacting to what the others do and changing their habits as they learn, so
that what happens is settled by no one of them. Nobody is in charge of it, and it
answers back when changed. So a "best practice" arrives in a new place without the
loops it worked in. As one pair of researchers puts it, there are "no universal
solutions to the challenges of complex health systems".[^4]

The drawing also shows where to push. A clinic should be sized after counting who
is outside the queue, and more sessions booked after counting what is booked
already. Work should be eased before a team reaches its tipping point. Where a
queue will not go, the people who cannot safely wait must not be at the back of
it.

The arrows have no sizes, so a drawing cannot say which loop wins. It is a claim
to be checked against counts, and numbers of nurses over years are worked out in
[Water in the Bath](/lectures/health-systems/stocks/).

{{% lectures/deeper %}}
Drawing your own, and other kinds of diagram
<!--slot-->

Name things that can go up or down. For each arrow, say who does what, as in
"people hear, and book". Give it a sign, mark the delays and count the minuses.
Then show it to the nurses and to people who queue or have given up, who will find
a missing arrow. Those who scale up a health service are advised to watch the local
setting and its incentives, expect side effects and keep adjusting as figures come
in.[^5] The [causal diagrams](/lectures/causal-inference/diagrams/) of the
course on causal inference are another tool, without loops, for finding what to
adjust for when estimating one effect.

{{% /lectures/deeper %}}

## No fourth evening yet

The adviser redraws the director's letter with the ring in it. The plan had left out the people who stayed
away and came once the wait grew shorter, and a fourth evening would meet any who
are still outside. The clinic did not fail, and there should be no fourth evening
until somebody has counted them.

[^1]: Sterman JD (2006). Learning from evidence in a complex world.
    *American Journal of Public Health*, 96(3).
    <https://doi.org/10.2105/AJPH.2005.066043>

[^2]: Brindley C, Lomas J, Siciliani L (2023). The effect of hospital
    spending on waiting times. *Health Economics*.
    <https://doi.org/10.1002/hec.4735>

[^3]: Aiken LH, Clarke SP, Sloane DM, Sochalski J, Silber JH (2002).
    Hospital nurse staffing and patient mortality, nurse burnout, and job
    dissatisfaction. *JAMA*, 288(16). <https://doi.org/10.1001/jama.288.16.1987>

[^4]: Greenhalgh T, Papoutsi C (2018). Studying complexity in health
    services research: desperately seeking an overdue paradigm shift. *BMC
    Medicine*, 16. <https://doi.org/10.1186/s12916-018-1089-4>

[^5]: Paina L, Peters DH (2012). Understanding pathways for scaling up health
    services through the lens of complex adaptive systems. *Health Policy and
    Planning*, 27(5). <https://doi.org/10.1093/heapol/czr054>
