---
title: Ask the Nurse First
description: >-
  An invented afternoon at a front desk is written down step by step and turned
  into five requirements that a screen can fail. A small calculation shows how
  many people should try a paper sketch, and why five is only a habit.
date: 2025-06-21T00:00:00.000Z
weight: 200
tags:
  - digital-health
  - requirements
  - usability
  - r
math: true
params:
  kind: lecture
---


A drawing of a new screen for the province arrives at the heart clinic in a
cardboard tube, and the director spreads it over your desk, because you
[look after the numbers](/lectures/digital-health/landscape/) that such screens
collect. It has twelve boxes, three colours and round corners, and its author
has never seen a front desk. "Looks clean," says the doctor. The engineer asks
what happens when the telephone rings half way through, and the drawing has no
answer.

The people who will use it work at places like a health centre with one desk, a
fan, a drawer and a nurse, and nobody has asked the nurse what is needed. So we
go and find out at one such desk. The desk is invented, like the province, and so
are its nurse, its patients and every minute we count there.

## Asking is only the start

The director has a quick way, which is to call a meeting and ask. In the meeting
the nurse thinks and says, "A faster computer." We could buy one by Friday, and
the queue would be there on Monday.

A friend giving the way to their house leaves out the gate that sticks, because
their hand has long since learned it. Much of a nurse's work is like that. So we
keep three things apart.

{{% lectures/table %}}
<div class="table-scroll">

| What the nurse says | What the nurse does | What the nurse needs |
|:-----------------------|:-----------------------|:-----------------------|
| "A faster computer" | Walks to the cupboard for an old card | The last visit without leaving the chair |
| "Fewer boxes" | Writes one number on a scrap first | A place to type where the measuring happens |
| "It loses things" | Starts again after a call | A half-filled form that waits |

</div>
<!--slot-->
Three invented examples in which the wish and the need differ.
{{% /lectures/table %}}

A meeting gives the first column and only watching gives the second. The third
we work out and check with the nurse.

Building with the future users in view from start to end has a name,
**user-centred design**. It is used loosely. Gulliksen and colleagues found no
agreed definition, and proposed one with 12 principles drawn from theory and from
many software projects.[^1]

## An afternoon beside the desk

Before watching, we ask. The nurse may say no, or stop us at any moment, and the
patients are told why a stranger is sitting there. We write down no names and
nothing about anybody's health. We say that we are studying the work and will not
use the notes to grade the worker, and we mean it.

Then we sit with a sheet of paper and a watch. For each step we note what was
done, with what, for how long, and whether something cut in. Here is what we
wrote for one returning patient, a person who has been before.

The notes become a picture of the **workflow**, the path that the work takes. We
draw it as it happened, with the paper, the scraps and the telephone. A drawing
of how the work ought to go would be much tidier and would tell us less.

<figure id="fig-morning">
<img src="figures/fig-morning-1.svg" alt="Twelve numbered boxes joined by a line, in three columns headed with the patient, on paper and on the screen. The line zigzags between the columns. Most boxes are in the paper column. The longest step is finding the card, 3 minutes. Finding the card, searching the list, copying to the card and ticking the tally carry a diamond for an interruption." loading="lazy">
<figcaption>Figure 1: One invented visit, from top to bottom, with the minutes of each step. The work crosses between patient, paper and screen. A diamond marks an interrupted step. Everything here is made up.</figcaption>
</figure>

The line in <a href="#fig-morning" class="quarto-xref">Figure 1</a> goes back and forth like a clerk with one stapler and
three rooms. The visit takes 11.5 minutes.

{{% lectures/walkthrough id="1" %}}
Where do the minutes of one invented visit go?
<!--slot-->

1.  Add the steps spent hunting: the card, the list, the old note.

    3 + 1.2 + 0.6 = 4.8

2.  Add the steps that write something a second time: the name typed, the pressure
    copied and typed, the tally.

    1 + 0.5 + 0.7 + 0.4 = 2.6

3.  Put the two together, as a share of the visit.

    4.8 + 2.6 = 7.4

    7.4 / 11.5 = 0.64

4.  For comparison, asking and measuring took 2.5 minutes.

{{% lectures/result %}}

About 64% of the visit went on looking and writing
again, and 22% on the patient.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
total <- sum(notes$minutes)
looking <- sum(notes$minutes[notes$looking])
again <- sum(notes$minutes[notes$again])
patient <- sum(notes$minutes[notes$tool == "patient"])
c(total = total, looking = looking, again = again,
  patient = patient, rest = total - looking - again - patient)
```

      total looking   again patient    rest 
       11.5     4.8     2.6     2.5     1.6 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The blood pressure is written three times and the card lives in a cupboard. Of the 12 steps, 4 were
interrupted, so whatever we build must survive being left.

This is a single visit on one quiet afternoon. A person who is watched may work
differently, and the month-end rush was nowhere in sight. So we go again on a bad
day. Our afternoon is only a beginning.

{{% lectures/deeper %}}
What one afternoon can miss
<!--slot-->

A review of 127 articles
on workflow, in healthcare and elsewhere, found watching and interviews to be the
methods used most, and studies often lasting weeks or months.[^2] It also
warns that a flow chart catches the routine and misses much of how care adapts.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# INVENTED: our notes on one returning patient at the desk
notes <- data.frame(
  step = c("Ask name", "Find card", "Name in book",
           "Type name", "Search list", "Take pressure",
           "On a scrap", "Copy to card", "Type pressure",
           "Read old note", "Next date", "Tick tally"),
  tool = c("patient", "paper", "paper", "screen", "screen",
           "patient", "paper", "paper", "screen", "paper",
           "paper", "paper"),
  minutes = c(0.5, 3.0, 0.8, 1.0, 1.2, 2.0,
              0.3, 0.5, 0.7, 0.6, 0.5, 0.4),
  looking = 1:12 %in% c(2, 5, 10),        # hunting for something
  again = 1:12 %in% c(4, 8, 9, 12),       # written once already
  interrupted = 1:12 %in% c(2, 5, 8, 12)
)
notes
```

                step    tool minutes looking again interrupted
    1       Ask name patient     0.5   FALSE FALSE       FALSE
    2      Find card   paper     3.0    TRUE FALSE        TRUE
    3   Name in book   paper     0.8   FALSE FALSE       FALSE
    4      Type name  screen     1.0   FALSE  TRUE       FALSE
    5    Search list  screen     1.2    TRUE FALSE        TRUE
    6  Take pressure patient     2.0   FALSE FALSE       FALSE
    7     On a scrap   paper     0.3   FALSE FALSE       FALSE
    8   Copy to card   paper     0.5   FALSE  TRUE        TRUE
    9  Type pressure  screen     0.7   FALSE  TRUE       FALSE
    10 Read old note   paper     0.6    TRUE FALSE       FALSE
    11     Next date   paper     0.5   FALSE FALSE       FALSE
    12    Tick tally   paper     0.4   FALSE  TRUE        TRUE

``` r
library(ggplot2)
notes$lane <- match(notes$tool, c("patient", "paper", "screen"))
notes$nr <- 1:12
ggplot(notes, aes(lane, nr)) +
  geom_path(colour = "#6b7178", linewidth = 0.8) +
  geom_tile(aes(fill = tool), width = 0.94, height = 0.78,
            colour = "#161c26", show.legend = FALSE) +
  geom_text(aes(label = paste0(step, ", ", minutes))) +
  geom_point(data = notes[notes$interrupted, ],
             aes(lane + 0.47, nr - 0.4),
             shape = 23, size = 4, colour = "#161c26",
             fill = "#d9822b") +
  scale_fill_manual(values = c(patient = "#ffffff",
                               paper = "#f4e3c8",
                               screen = "#d3e9ea")) +
  scale_x_continuous(breaks = 1:3, position = "top",
                     limits = c(0.5, 3.52),
                     labels = c("With the\npatient", "On paper",
                                "On the\nscreen")) +
  scale_y_reverse() +
  labs(x = NULL, y = NULL) +
  theme(panel.grid.major = element_blank(),
        axis.text.y = element_blank())
```

{{% lectures/then %}}
Where do the minutes of one invented visit go?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Sentences that a test can fail

"The system shall be user-friendly." Every seller can agree to this, since no
test can show it to be false. What we want is a **requirement**, a sentence that
says who can do what, under which conditions and how well, so that a test can
say no.

Take the hunt for the card. "The nurse finds a returning patient within 20
seconds, 9 times in 10." To test it we need a working trial version, invented
patients, a nurse and a watch.

{{% lectures/walkthrough id="2" %}}
Does this trial screen meet the requirement?
<!--slot-->

1.  Ten tries, in seconds.

    9, 11, 12, 8, 14, 10, 13, 41, 9, 38

2.  The average is comfortable.

    165 / 10 = 16.5

3.  Count the tries that took 20 seconds or less.

    8 of 10

{{% lectures/result %}}

The average is under 20 seconds, and the screen still fails: it needed 9 tries in
time and had 8.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
# INVENTED: seconds to find a returning patient, ten tries
seconds <- c(9, 11, 12, 8, 14, 10, 13, 41, 9, 38)
c(average = mean(seconds), within_20 = sum(seconds <= 20))
```

      average within_20 
         16.5       8.0 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Perhaps the two slow tries were villagers who share a name. An average files
them away, and the queue does not.

{{% lectures/deeper %}}
How much do ten tries prove?
<!--slot-->

Less than one would like. Suppose a screen really succeeds 7 times in 10, and
every try is independent of the others. It still passes "9 of 10" with chance
15%. A screen that really succeeds 9 times in 10 passes
with chance 74%.

Ask for 45 of 50 instead, and the poor screen passes less than once in
1,300 such trials. The good one passes with chance
62%. A screen that is exactly as good as the sentence
will often fail it, however long we test. So aim well above the line, and write
the number of tries into the requirement.

{{% /lectures/deeper %}}

From our invented afternoon we take five. Each gets a rank. **Must** means we do
not switch on without it. **Should** means important, with a way round for a
while. **Could** means welcome if cheap. **Not now** is written down too, such as
messages to patients' telephones, so that the quarrel need not be held again.

{{% lectures/table %}}
<div class="table-scroll">

| Requirement | How we test it | Rank |
|:-----------------------|:-----------------------|:-----------------------|
| A returning patient is found within 20 seconds, 9 times in 10 | Stopwatch, invented patients | Must |
| No number is written twice | Watch 10 visits, count copies | Must |
| After a call, the half-filled form is still there, 10 times in 10 | Interrupt on purpose | Must |
| Every job works without a mouse, and no meaning rests on colour alone | Unplug it, print in grey | Must |
| The monthly tally comes from what was typed | Compare with a hand count | Should |

</div>
<!--slot-->
Five requirements from one invented afternoon.
{{% /lectures/table %}}

Printing the next date on the patient's slip is a could.

{{% lectures/code %}}

``` r
# Chance of passing: at least "need" successes in "tries"
passes <- function(rate, tries, need) {
  1 - pbinom(need - 1, tries, rate)
}
c(poor_10 = passes(0.7, 10, 9), good_10 = passes(0.9, 10, 9),
  poor_50 = passes(0.7, 50, 45), good_50 = passes(0.9, 50, 45))
```

         poor_10      good_10      poor_50      good_50 
    0.1493083459 0.7360989291 0.0007228617 0.6161230077 

{{% /lectures/code %}}

## There is no average nurse

Who is "the user"? Our notes suggest two, both invented. The old hand has had
this desk for twenty years, knows every family, reads with glasses and types with
two fingers. The newcomer covers Saturdays, types fast and knows no faces.

Blend them and you get a nurse with ten years and middling eyesight, who will
never come to work. Better to keep them apart. Such a made-up person who stands
for a group of real ones is called a **persona**. LeRouge and colleagues built
profiles and personas of older people in China with diabetes, and found them
useful in designing a telephone application.[^3] A persona built without
watching anybody is only fiction with a name.

The old hand's glasses also belong in the requirements from the first day. The
Web Content Accessibility Guidelines, written for web pages and a fair list for
any screen, ask that colour is not the only way to show something, that
everything can be done with a keyboard, and that ordinary text stands out from
its background by a contrast of at least 4.5 to 1.[^4] Added later, such
things can mean a rebuild. What a patient needs from a door like this is in
[Who Is Left Outside?](/lectures/digital-health/divide/).

## The screen on paper

Before any program, we draw the screens on paper. The nurse "registers a returning
patient" by tapping with a finger, and one of us plays the computer and swaps the
sheets. Paper is cheap, and people feel free to scribble on it. The nurse taps
where the old card's number should be. There is nothing there. We draw it in,
during lunch.

We ask the engineer how many nurses should try it. "Five," says the engineer,
who has heard this somewhere. Suppose each tester, on their own, stumbles on a certain fault with
the same chance. Then the chance that at least one of them shows it to us can be
worked out.

{{% lectures/walkthrough id="3" %}}
Will five testers show us a fault?
<!--slot-->

1.  Take a fault that each tester meets with chance 0.31. One tester misses it
    with chance

    1 - 0.31 = 0.69

2.  All five miss it with that chance, five times over.

    0.69 × 0.69 × 0.69 × 0.69 × 0.69 = 0.16

3.  In every other case at least one of them meets it.

    1 - 0.16 = 0.84

4.  The same sum for a fault that only 1 tester in 10 meets:

    1 - 0.9 × 0.9 × 0.9 × 0.9 × 0.9 = 0.41

{{% lectures/result %}}

Five testers will probably show us the first fault (84%) and
will more likely than not miss the second (41% seen).

{{% /lectures/result %}}
{{% lectures/formula %}}

$$P = 1 - (1 - p)^n$$

\(p\) is the chance that one tester meets the fault, \(n\) the number of testers,
and \(P\) the chance that at least one of them does.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
# Chance that at least one of n testers runs into a fault that
# each of them meets with chance p
seen <- function(p, n) 1 - (1 - p)^n
round(c(common = seen(0.31, 5), rare = seen(0.10, 5)), 3)
```

    common   rare 
     0.844  0.410 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}
<figure id="fig-testers">
<img src="figures/fig-testers-1.svg" alt="Three rising curves of the chance to see a fault against the number of testers from 1 to 20. A fault that 1 tester in 2 meets is near certain by 7 testers. One that 31 in 100 meet passes 80 percent at 5 testers. One that 1 in 10 meets is at 41 percent with 5 testers and reaches 80 percent only at 16." loading="lazy">
<figcaption>Figure 2: The rarer the stumble, the more testers it takes. A calculation, not data: each tester is assumed to meet the fault with the same chance, independently.</figcaption>
</figure>

In <a href="#fig-testers" class="quarto-xref">Figure 2</a>, an 80% chance takes 5 testers for the middle
fault and 16 for the rarest.

{{% lectures/keynumber %}}
41%
<!--slot-->

is the chance that five testers show you a fault that each meets 1 time in 10.

{{% /lectures/keynumber %}}

So five is a habit, and a sensible one for the faults that trip many. It never
means that five people find nearly everything. Test with a few, mend, and test
again with others. A fault that could harm a patient deserves a harder look,
however rarely it shows.

{{% lectures/deeper %}}
Where does five come from?
<!--slot-->

Nielsen and Landauer modelled the finding of usability problems across 11
studies.[^5] In a column of 2000, Nielsen wrote that one user
typically shows 31% of the problems, so that five show about 85%, and advised
three rounds of five rather than one of fifteen, to mend and retest between
them.[^6] Virzi's experiments had found 80% of problems with four or five
subjects.[^7]

Faulkner tested 60 users and then drew random groups of five from them. Some
groups found 99% of the problems and others only 55%. With ten users the worst
group found 80%, with twenty 95%.[^8] An average over studies is no
promise for yours.

Let half of the faults be met with chance 0.52 and half with chance 0.10. The
average chance is 0.31, as before. Five testers are expected to show
97% of the easy ones and 41% of the hard
ones, so 69% of all, against
84% if every fault were alike.

The sum also takes the testers to be independent and alike. Five nurses trained
by the same person may share their habits, and then behave more like fewer than
five. And somebody has to notice the stumble and write it down.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# How many testers for an 80% chance to see the fault at least once?
needed <- function(p) ceiling(log(0.2) / log(1 - p))
round(c(half = needed(0.5), third = needed(0.31),
        tenth = needed(0.1)))
```

     half third tenth 
        3     5    16 

``` r
curves <- expand.grid(n = 1:20, p = c(0.5, 0.31, 0.1))
curves$seen <- seen(curves$p, curves$n)
ggplot(curves, aes(n, seen, group = p)) +
  geom_vline(xintercept = 5, colour = "#6b7178", linetype = "dotted") +
  geom_line(aes(linetype = factor(p)), colour = "#0f7981",
            linewidth = 1, show.legend = FALSE) +
  annotate("text", x = c(10.8, 9.5, 13), y = c(1.06, 0.87, 0.6),
           label = c("1 tester in 2 meets it", "about 1 in 3",
                     "1 in 10")) +
  scale_x_continuous(breaks = c(1, 5, 10, 15, 20)) +
  scale_y_continuous(limits = c(0, 1.1), breaks = 0:4 / 4,
                     labels = paste0(25 * 0:4, "%")) +
  labs(x = "Number of testers", y = "Chance to see the fault")
```

``` r
# Half of the faults are easy to meet, half hard; mean p is 0.31
p <- c(easy = 0.52, hard = 0.10)
c(each = seen(p, 5), together = mean(seen(p, 5)),
  if_all_alike = seen(mean(p), 5))
```

       each.easy    each.hard     together if_all_alike 
       0.9745196    0.4095100    0.6920148    0.8435969 

{{% /lectures/code %}}

## From a guideline to a rule

Some needs come from care rather than from the desk. The doctor has a sentence for
us, invented and harmless: "Height should be measured again from time to time."
A computer cannot do "from time to time".

The World Health Organization describes a path from guideline to software, under
the name SMART guidelines: standards-based, machine-readable, adaptive,
requirements-based and testable.[^9] It has five layers.[^10] Here they are,
with our sentence sent down them.

{{% lectures/table %}}
<div class="table-scroll">

| Layer | What our reminder looks like there |
|:-----------------------------------|:-----------------------------------|
| 1\. Narrative guideline | The sentence, in words |
| 2\. Digital adaptation kit | At arrival, if the height is over two years old, one line the nurse may skip |
| 3\. Machine-readable recommendation | The same as code, in a standard form, with test cases |
| 4\. Reference software | A program in which the line appears |
| 5\. Precision health model | Analysis of use: how often shown, how often followed |

</div>
<!--slot-->
Layer names as the World Health Organization gives them. The reminder is
invented.
{{% /lectures/table %}}

The second layer is where people decide things. Somebody must say who is reminded,
when, and what "time to time" means, and sign it. That layer also holds personas,
drawings of workflow and lists of requirements, much like ours. Mehl and
colleagues introduced the approach in 2021.[^11] For what happens when such
lines multiply, see
[The Alarm That Cried Wolf](/lectures/interoperability/decision-support/).

{{% lectures/deeper %}}
The rule as code, and the patient it forgot
<!--slot-->

We test with four invented patients: measured this January, in 2022, exactly two
years ago today, and never.

{{% lectures/table %}}
<div class="table-scroll">

| Last height         | First rule | Repaired |
|:--------------------|:-----------|:---------|
| January 2025        | silent     | silent   |
| March 2022          | remind     | remind   |
| Two years ago today | silent     | silent   |
| Never               | no answer  | remind   |

</div>
<!--slot-->
Four test cases for an invented rule.
{{% /lectures/table %}}

The first rule gives no answer for a patient who has no height at all, the one
for whom a reminder matters most. The sentence forgot to say. The third case is
about the edge: "over two years" leaves the exact day out, and somebody should
agree that this is wanted. Here two years are counted as 731 days, which a leap
day makes right for these dates and wrong for some others. Real code should count
by the calendar.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
# INVENTED rule, for practice only: no clinical advice
today <- as.Date("2025-06-21")
last <- as.Date(c("2025-01-10", "2022-03-05", "2023-06-21", NA))
first_try <- today - last > 731     # over two years
remind <- is.na(last) | first_try   # ... or never measured
data.frame(last, first_try, remind)
```

            last first_try remind
    1 2025-01-10     FALSE  FALSE
    2 2022-03-05      TRUE   TRUE
    3 2023-06-21     FALSE  FALSE
    4       <NA>        NA   TRUE

{{% /lectures/code %}}

## An afternoon of your own

1.  Ask the person at the desk, and tell the patients.
2.  Sit for an afternoon. Write step, tool, minutes and interruption.
3.  Draw it as it went, and show the drawing to the person you watched.
4.  Write five sentences that a test could fail, and rank them.
5.  Sketch on paper, let a few people try, mend, try again.

It is cheaper to meet complaints now than as
[notes stuck to a screen](/lectures/interoperability/adoption/).

## What the nurse changes

So what does the clinic need? We take the five sentences back to the desk. The
nurse reads them between two patients, takes the pencil and adds to the third
that the half-filled form must also still be there after the power has gone.
"That happens more than the telephone," the nurse says, and hands the pencil back.

{{% lectures/takeaway %}}

At our invented desk, 64% of one visit went on
looking things up and writing them again, against 22% on the
patient. From it came five requirements that a test can fail, and the nurse
changed one.

{{% /lectures/takeaway %}}

The engineer rolls the drawing back into its tube.

[^1]: Gulliksen J, Göransson B, Boivie I, et al. (2003). Key principles
    for user-centred systems design. *Behaviour & Information Technology*.
    <https://doi.org/10.1080/01449290310001624329>

[^2]: Unertl KM, Novak LL, Johnson KB, Lorenzi NM (2010). Traversing the
    many paths of workflow research. *Journal of the American Medical Informatics
    Association*. <https://doi.org/10.1136/jamia.2010.004333>

[^3]: LeRouge C, Ma J, Sneha S, Tolle K (2013). User profiles and personas
    in the design and development of consumer health technologies.
    *International Journal of Medical Informatics*.
    <https://doi.org/10.1016/j.ijmedinf.2011.03.006>

[^4]: World Wide Web Consortium (2024). Web Content Accessibility Guidelines
    (WCAG) 2.2, criteria 1.4.1, 1.4.3 and 2.1.1.
    <https://www.w3.org/TR/WCAG22/>

[^5]: Nielsen J, Landauer TK (1993). A mathematical model of the finding
    of usability problems. *Proceedings of INTERCHI '93*.
    <https://doi.org/10.1145/169059.169166>

[^6]: Nielsen J (2000). Why you only need to test with 5 users. Nielsen
    Norman Group.
    <https://www.nngroup.com/articles/why-you-only-need-to-test-with-5-users/>

[^7]: Virzi RA (1992). Refining the test phase of usability evaluation: how
    many subjects is enough? *Human Factors*.
    <https://doi.org/10.1177/001872089203400407>

[^8]: Faulkner L (2003). Beyond the five-user assumption: benefits of
    increased sample sizes in usability testing. *Behavior Research Methods,
    Instruments, & Computers*. <https://doi.org/10.3758/BF03195514>

[^9]: World Health Organization. SMART guidelines.
    <https://www.who.int/teams/digital-health-and-innovation/smart-guidelines>

[^10]: World Health Organization (2021). SMART Guidelines: advancing guideline
    use in the digital age (slides).
    <https://cdn.who.int/media/docs/default-source/digital-health-documents/who-smart-guidelines_deckforlandingpage_final.pptx>

[^11]: Mehl G, Tunçalp Ö, Ratanaprayul N, et al. (2021). WHO SMART guidelines:
    optimising country-level use of guideline recommendations in the digital age.
    *The Lancet Digital Health*.
    <https://doi.org/10.1016/S2589-7500(21)00038-8>
