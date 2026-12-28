---
title: Now Commit to It
description: >-
  One half of the students' answers suggested three things behind 23 questions,
  but not the three questionnaires. In the other half we write our theories down
  first, test them, and see what happens when a model is patched until it looks
  beautiful.
date: 2023-08-19T00:00:00.000Z
weight: 80
tags:
  - psychology
  - factor-analysis
  - lavaan
  - r
math: true
aliases:
  - /lectures/stats-in-psych/cfa/
  - /lectures/stats-in-psych/cfa/slide/
params:
  kind: lecture
---


"Write it down before you see the new patients," says the psychologist.

"They are students," says the doctor.

"Then practise on students," says the psychologist. "It is the habit that we
need."

They are talking at the [heart
clinic](/lectures/psychological-statistics/constructs/) whose numbers you look
after. The sheet on the table
has 23 questions. The **PHQ-9** asks nine about symptoms of depression, the
**GAD-7** seven about anxiety, and the **Insomnia Severity Index** (ISI) seven
about poor sleep. All three screen and none of them diagnoses. The answers come
from students at a medical university in China who answered online in 2021, and
our heart patients are not among them.[^1]

In [How Many Things Are We Asking?](/lectures/psychological-statistics/efa/) we
searched a random half of these students for **factors**, which are hidden
things, such as worry, that move several answers together. We settled on three,
by judgement, and they did not match the three questionnaires. One, insomnia,
took in the PHQ-9's question on sleep. Another, anxiety, drew in PHQ-9 questions
6 to 9. The third, low mood, was left with little interest, feeling down, tired
and, weakly, appetite. With five factors instead, most of the PHQ-9 came back
together. A structure found by searching has been shaped by the students who
were searched, so the other half stayed shut.

## Call the pocket first

A billiards player names the pocket before striking. A ball that drops where it
was called shows something, while one claimed afterwards shows little. So before
opening the second half, 1,594 students, we
write this note.

1.  **Theory one** is that a single distress lies behind all 23 questions.
2.  **Theory two, the one we commit to**, has three factors, depression, anxiety
    and insomnia, one for each questionnaire and correlated with each other. The
    sheets were built this way, and their totals are what people add up and act
    on.
3.  **A rival, taken from the first half**, puts each question where it leaned
    most. PHQ-9 questions 6 to 9 move to anxiety, and the sleep question to
    insomnia.
4.  **One change to theory two is allowed.** The PHQ-9's sleep question may also
    belong to insomnia, because it sat there in the first half.
5.  **The judge** is how well each theory rebuilds what the second half answered.

The second half is not wholly untouched, since other chapters use all the
students. What it has not done is help to choose these models.

{{% lectures/code %}}

``` r
mind <- read.csv("../../data/mind.csv")
# seven stress items are stored reversed, see "You Cannot Weigh Sadness"
pressed <- mind[paste0("pss", 1:14)]
turned <- c(4, 5, 6, 7, 9, 10, 13)
pressed[turned] <- 6 - pressed[turned]
same_button <- apply(pressed, 1, function(x) length(unique(x)) == 1)
too_fast <- mind$phq_sec < 1 | mind$pss_sec < 1
mind <- mind[mind$age >= 18 & mind$age <= 60 &
               !same_button & !too_fast, ]
mind$phq <- rowSums(mind[paste0("phq", 1:9)])
mind$gad <- rowSums(mind[paste0("gad", 1:7)])
mind$isi <- rowSums(mind[paste0("isi", 1:7)])
mind$stress <- rowSums(mind[paste0("pss", 1:14)]) - 14 # 0 to 56

set.seed(2020)
half <- sample(nrow(mind), floor(nrow(mind) / 2))
explore <- mind[half, ]
confirm <- mind[-half, ]
c(explore = nrow(explore), confirm = nrow(confirm))
```

    explore confirm 
       1594    1594 

{{% /lectures/code %}}

## Every arrow is a promise

Last time every question was free to lean on every factor. That was
**exploratory** factor analysis. **Confirmatory factor analysis** (CFA) starts
from a drawing. Each arrow we leave out is a promise that the link is exactly
zero. A promise can be broken, so the drawing can be wrong.

In <a href="#fig-paths" class="quarto-xref">Figure 1</a>, ovals are factors, boxes are questions (**items**), and an arrow says "this
answer depends on that factor".

<figure id="fig-paths">
<img src="figures/fig-paths-1.svg" alt="Two diagrams, each with three ovals for depression, anxiety and insomnia on the left and nine boxes for questions on the right. In the top one, exploratory, arrows run from every oval to every question, a dense web. In the bottom one, confirmatory, each oval has arrows to its own three questions only. Arcs join the ovals." loading="lazy">
<figcaption>Figure 1: Nine of the students’ 23 questions. Top: every arrow is allowed. Bottom: only ours. Arcs join correlated factors.</figcaption>
</figure>
{{% lectures/code %}}

``` r
# the 23 questions in a few plain words
question <- c(
  phq1 = "little interest", phq2 = "feeling down",
  phq3 = "PHQ-9 sleep question", phq4 = "feeling tired",
  phq5 = "appetite", phq6 = "feeling a failure",
  phq7 = "concentrating", phq8 = "slow or restless",
  phq9 = "better off dead or self-harm",
  gad1 = "feeling nervous", gad2 = "cannot stop worrying",
  gad3 = "worrying too much", gad4 = "trouble relaxing",
  gad5 = "restlessness", gad6 = "easily annoyed",
  gad7 = "feeling afraid",
  isi1 = "falling asleep", isi2 = "staying asleep",
  isi3 = "waking too early", isi4 = "unhappy with sleep",
  isi5 = "sleep gets in the way", isi6 = "others notice it",
  isi7 = "worried about sleep")
```

``` r
library(ggplot2)
panels <- c("Exploratory: every arrow is allowed",
            "Confirmatory: only our arrows")
items_9 <- data.frame(
  y = c(11:9, 7:5, 3:1),
  item = question[paste0(rep(c("phq", "gad", "isi"), each = 3), 1:3)],
  factor = rep(1:3, each = 3))
items_9$item <- sub("PHQ-9 sleep question", "trouble with sleep",
                    items_9$item)
ovals <- data.frame(y = c(10, 6, 2),
  name = c("Depression", "Anxiety", "Insomnia"))
arrows <- merge(data.frame(from = 1:3), items_9)
arrows$start <- ovals$y[arrows$from]
arrows <- rbind(
  cbind(arrows, panel = panels[1]),
  cbind(arrows[arrows$from == arrows$factor, ], panel = panels[2]))
arrows$panel <- factor(arrows$panel, panels)
angle <- seq(0, 2 * pi, length.out = 60)
shapes <- do.call(rbind, lapply(1:3, function(i) data.frame(
  factor = i, x = 2.2 + 1.35 * cos(angle),
  y = ovals$y[i] + 0.9 * sin(angle))))
ggplot(arrows) +
  geom_segment(aes(x = 3.55, y = start, xend = 5.6, yend = y),
    arrow = arrow(length = unit(5, "pt")), colour = "#484d54") +
  geom_polygon(data = shapes, aes(x, y, group = factor),
    fill = "white", colour = "#0f7981", linewidth = 1) +
  geom_text(data = ovals, aes(2.2, y, label = name)) +
  geom_rect(data = items_9, aes(xmin = 5.7, xmax = 10,
    ymin = y - 0.44, ymax = y + 0.44),
    fill = "white", colour = "#484d54") +
  geom_text(data = items_9, aes(5.85, y, label = item), hjust = 0) +
  annotate("curve", x = 0.85, xend = 0.85, y = c(6, 2),
    yend = c(10, 6), curvature = -0.5, colour = "#8a4b00") +
  annotate("curve", x = 0.85, xend = 0.85, y = 2, yend = 10,
    curvature = -0.45, colour = "#8a4b00") +
  facet_wrap(~panel, ncol = 1) +
  coord_cartesian(xlim = c(-1.1, 10), expand = FALSE) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank(),
        plot.margin = margin(4, 6, 4, 2))
```

{{% /lectures/code %}}

## A recipe for correlations

A drawing has no numbers yet. The computer now gives each arrow a strength,
called a **loading**, and each arc a correlation between two factors. It picks
the values that come closest to what the students answered.[^2]

A loading is read like a [correlation](/lectures/biostatistics/cor/). At 0 the
answer ignores its factor, and at 1 it follows it exactly. Worrying too much
follows anxiety closely, with a loading of 0.79. Waking too
early follows insomnia only loosely, with 0.44.

Item 9 of the PHQ-9 asks about thoughts of being better off dead or of hurting
oneself. 95 of these students answered above 0, an answer
that in a real clinic a person follows up the same day. Its loading is
only 0.40, partly because nearly everyone answers "not at all",
which leaves little to move together.

The three factors are far from separate. Depression and anxiety correlate at
0.86, depression and insomnia at
0.72, anxiety and insomnia at
0.63. With these numbers the drawing becomes a recipe for how closely any two answers
should move together.

{{% lectures/walkthrough id="1" %}}
What correlation does the model expect between two questions?
<!--slot-->

1.  Little interest and feeling down are on one factor, so we multiply their
    loadings.

    0.704 × 0.710 =
    0.50

2.  Little interest and feeling nervous are on two factors. We take loading
    times the correlation of the factors times loading.

    0.704 × 0.862 ×
    0.732 =
    0.44

3.  The same rule serves the PHQ-9's sleep question and the ISI's question on
    falling asleep.

    0.674 × 0.721 ×
    0.774 =
    0.38

{{% lectures/result %}}

The students gave 0.58, 0.50
and 0.65, in the same order. The first two expectations
are a little low, the third is far off.

{{% /lectures/result %}}
{{% lectures/formula %}}

\(\lambda_a\) is the loading of question <span class="lc-nowrap">\(a\),</span> and \(\phi_{AB}\) the
correlation of factors \(A\) and <span class="lc-nowrap">\(B\).</span> Two questions on the same factor:

$$r_{ab} = \lambda_a \, \lambda_b$$

Two questions on different factors:

$$r_{ab} = \lambda_a \, \phi_{AB} \, \lambda_b$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
seen <- cor(confirm[items])
rebuilt <- unclass(lavInspect(fit3, "cor.ov"))[items, items]
pairs <- rbind(c("phq1", "phq2"), c("phq1", "gad1"),
               c("phq3", "isi1"))
data.frame(a = pairs[, 1], b = pairs[, 2],
           seen = round(seen[pairs], 2),
           rebuilt = round(rebuilt[pairs], 2))
```

         a    b seen rebuilt
    1 phq1 phq2 0.58    0.50
    2 phq1 gad1 0.50    0.44
    3 phq3 isi1 0.65    0.38

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The third pair is two questions on sleep from two different sheets, and our
drawing gives it no arrow that could do more.

{{% lectures/deeper %}}
How the model is fitted, and the ruler for a hidden thing
<!--slot-->

The estimator is [**robust maximum likelihood**](/lectures/statistics/likelihood/) (MLR in the package `lavaan`).
It treats the answers 0, 1, 2, 3 as numbers, and corrects the test and the
standard errors because such numbers are far from a bell curve. In the code,
`=~` means "is measured by".

A hidden thing has no unit: nobody has a kilogram of worry. We must lend it
one, in one of two ways. By default `lavaan` measures each factor in the units
of its first question, whose loading it fixes at 1. With `std.lv = TRUE` the
factor gets a standard deviation of 1 instead, so that every question gets its
own loading and the factor covariances are correlations.

In the first list of values the first question is missing, because it was fixed
at 1. The chi-squared is the same, so it is the same model. Only the ruler
differs.

{{% lectures/table %}}
<div class="table-scroll">

| Question                     | Factor     | Loading |
|:-----------------------------|:-----------|--------:|
| Little interest              | Depression |    0.70 |
| Trouble with sleep           | Depression |    0.67 |
| Better off dead or self-harm | Depression |    0.40 |
| Worrying too much            | Anxiety    |    0.79 |
| Falling asleep               | Insomnia   |    0.77 |
| Waking too early             | Insomnia   |    0.44 |

</div>
<!--slot-->
Six loadings, students, second half.
{{% /lectures/table %}}

In the code, `summary(fit3, standardized = TRUE)` prints everything about the
model, over several screens. The table shows six of the 23 loadings. They are the fully standardised
ones (`std.all`), with the
question in standard deviations too. The raw estimate (`est`) is in points of
the question per standard deviation of the factor, and comes with a standard
error. What a factor leaves unexplained in a question is its **uniqueness**,
here 1 minus the squared loading. For item 9 it is
0.84, so most of what that answer does has nothing to do
with the common factor.

{{% lectures/code %}}

``` r
marker <- cfa(three, data = confirm, estimator = "MLR")
c(first_item_1 = fitMeasures(marker, "chisq")[[1]],
  factor_sd_1 = fitMeasures(fit3, "chisq")[[1]])
```

    first_item_1  factor_sd_1 
        1939.199     1939.199 

``` r
round(head(coef(marker), 2), 2)
```

    depression=~phq2 depression=~phq3 
                0.89             1.02 

``` r
round(head(coef(fit3), 3), 2)
```

    depression=~phq1 depression=~phq2 depression=~phq3 
                0.45             0.40             0.46 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(lavaan)
three <- '
  depression =~ phq1 + phq2 + phq3 + phq4 + phq5 +
                phq6 + phq7 + phq8 + phq9
  anxiety  =~ gad1 + gad2 + gad3 + gad4 + gad5 + gad6 + gad7
  insomnia =~ isi1 + isi2 + isi3 + isi4 + isi5 + isi6 + isi7
'
items <- c(paste0("phq", 1:9), paste0("gad", 1:7),
           paste0("isi", 1:7))
one <- paste("distress =~", paste(items, collapse = " + "))
fit3 <- cfa(three, data = confirm, estimator = "MLR",
            std.lv = TRUE)
fit1 <- cfa(one, data = confirm, estimator = "MLR",
            std.lv = TRUE)
```

``` r
est <- parameterEstimates(fit3, standardized = TRUE)
some <- c("phq1", "phq3", "phq9", "gad3", "isi1", "isi3")
shown <- est[est$op == "=~" & est$rhs %in% some,
             c("lhs", "rhs", "est", "se", "std.all")]
print(format(shown, digits = 2), row.names = FALSE)
```

            lhs  rhs  est    se std.all
     depression phq1 0.45 0.018    0.70
     depression phq3 0.46 0.021    0.67
     depression phq9 0.11 0.016    0.40
        anxiety gad3 0.47 0.019    0.79
       insomnia isi1 0.57 0.026    0.77
       insomnia isi3 0.22 0.020    0.44

``` r
between <- est[est$op == "~~" & est$lhs != est$rhs,
               c("lhs", "rhs", "std.all", "se")]
print(format(between, digits = 2), row.names = FALSE)
```

            lhs      rhs std.all    se
     depression  anxiety    0.86 0.015
     depression insomnia    0.72 0.021
        anxiety insomnia    0.63 0.026

``` r
own <- est[est$op == "~~" & est$lhs == est$rhs &
             est$lhs %in% some, c("lhs", "std.all")]
print(format(own, digits = 2), row.names = FALSE)
```

      lhs std.all
     phq1    0.50
     phq3    0.55
     phq9    0.84
     gad3    0.37
     isi1    0.40
     isi3    0.81

{{% lectures/then %}}
What correlation does the model expect between two questions?
{{% /lectures/then %}}
{{% lectures/then %}}
How the model is fitted, and the ruler for a hidden thing
{{% /lectures/then %}}
{{% /lectures/code %}}

## One number for 253 gaps

The 23 questions make 253 pairs, too many to walk through. **Fit** measures boil
their gaps down to one number. We use three.

- **CFI** places a model between a hopeless one, in which no question is related
  to any other (0), and one with no misfit that can be detected (1).
- **RMSEA** is the misfit beyond chance, shared out over the things the drawing
  rules out. 0 is best.
- **SRMR** is roughly the typical gap between a seen and a rebuilt correlation.
  0 is best.

{{% lectures/table id="tbl-two" %}}

<div class="table-scroll">

| Theory               |   CFI | RMSEA |  SRMR |
|:---------------------|------:|------:|------:|
| One distress         | 0.787 | 0.101 | 0.072 |
| Three questionnaires | 0.912 | 0.065 | 0.048 |

</div>

<!--slot-->
Table 1: Students, second half. Three factors against one.
{{% /lectures/table %}}

One distress does not rebuild these answers. A stricter test, which asks
whether a drawing is *exactly* right, rejects both theories; with this many
students it notices even small flaws.

{{% lectures/keynumber %}}
0.91
<!--slot-->

is the CFI of the theory we committed to. A widely quoted line for a good fit is
0.95.

{{% /lectures/keynumber %}}

That line and its companions, RMSEA close to 0.06 and SRMR close to 0.08, come
from a simulation study.[^3] Ours passes on SRMR, misses RMSEA by a little and
misses CFI by more. Others warn that these are not golden rules.[^4] Call it
a lukewarm fit, far better than one factor and not good enough to stop looking.

{{% lectures/code %}}

``` r
fit_row <- function(fit) {
  m <- fitMeasures(fit, c("chisq.scaled", "df.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust",
    "rmsea.ci.lower.robust", "rmsea.ci.upper.robust", "srmr"))
  names(m) <- c("chisq", "df", "cfi", "tli", "rmsea",
                "low", "high", "srmr")
  round(m, 3)
}
rbind(one = fit_row(fit1), three = fit_row(fit3))
```

             chisq  df   cfi   tli rmsea   low  high  srmr
    one   2394.752 230 0.787 0.766 0.101 0.097 0.105 0.072
    three 1128.681 227 0.912 0.902 0.065 0.062 0.069 0.048

``` r
fitMeasures(fit3, "pvalue.scaled")
```

    pvalue.scaled 
                0 

{{% /lectures/code %}}

## Where it hurts

One number cannot say what is wrong. The gaps themselves can, pair by pair.

<figure id="fig-worst">
<img src="figures/fig-worst-1.svg" alt="A dot chart of eight pairs of questions, each with two marks: the correlation in the students' answers and the one the model rebuilds. The widest gap is between the PHQ-9 sleep question and falling asleep, 0.65 against 0.38. Next come the same question paired with unhappiness about sleep and with worry about sleep." loading="lazy">
<figcaption>Figure 2: Students, second half. The eight pairs that three factors rebuild worst.</figcaption>
</figure>

In <a href="#fig-worst" class="quarto-xref">Figure 2</a> the sore spot is sleep. The PHQ-9's sleep question hangs together
with the ISI's questions much more than the drawing allows. Some ISI questions
also stick to each other, and so do the two questions on restlessness, one in
the PHQ-9 and one in the GAD-7.

The software can also list which missing arrow would help most. At the top of
that list stands the one our note allowed: the sleep question belongs to
insomnia too.

With that one arrow, CFI rises to 0.931 and RMSEA falls
to 0.058. The question now leans
0.54 on insomnia and
0.27 on depression. This one we
predicted. The rest of the software's list we did not.

{{% lectures/deeper %}}
Every fit measure, the whole grid of gaps, and the list of missing arrows
<!--slot-->

The strict test is **chi-squared**. If the model were exactly right, a misfit
as large as 1129 on
227 degrees of freedom would practically never happen by
chance. No model of 23 answers is exactly right. The lines of 0.95 (for CFI
and TLI), 0.06 and 0.08 are Hu and Bentler's, and ours misses the one for TLI
too. Marsh and others found that many wrong models in that study
fitted well enough to be called acceptable, and that the measures did better at
comparing one model with another. **TLI** makes the same
comparison as CFI and charges more for extra arrows. RMSEA comes with a 90%
interval (`low` and `high` in the code's output): for three factors
0.062 to 0.069. For CFI, TLI and
RMSEA, `lavaan` prints plain, `.scaled` and `.robust` versions, and we read the
robust ones.

<a href="#fig-resid" class="quarto-xref">Figure 3</a> shows the gap for all 253 pairs, the **residual correlations**.

<figure id="fig-resid">
<img src="figures/fig-resid-1.svg" alt="A triangular grid of the 23 questions against each other, mostly pale. The darkest cell is between D3, the PHQ-9 sleep question, and S1, falling asleep. D3 also has positive gaps with other sleep questions. There are smaller gaps between neighbouring sleep questions and between D8 and A5." loading="lazy">
<figcaption>Figure 3: Students, second half. Seen minus rebuilt correlation for each pair of the 23 questions. D1 to D9 are the PHQ-9 questions, A1 to A7 the GAD-7, S1 to S7 the sleep sheet. Teal: the model rebuilds too little. Brown: too much.</figcaption>
</figure>

A **modification index** estimates how much the (unscaled) chi-squared would
drop if one thing that we fixed at zero were set free: a new arrow from a
factor, or something two questions share besides their factors. The expected
size is in standardised units.

{{% lectures/table %}}
<div class="table-scroll">

| Change                                              | Drop |  Size |
|:----------------------------------------------------|-----:|------:|
| PHQ-9 sleep question: arrow from insomnia           |  328 |  0.62 |
| PHQ-9 sleep question and falling asleep share more  |  163 |  0.36 |
| falling asleep and staying asleep share more        |  124 |  0.34 |
| staying asleep and waking too early share more      |  118 |  0.29 |
| falling asleep and sleep gets in the way share more |  109 | -0.31 |

</div>
<!--slot-->
The five largest modification indices.
{{% /lectures/table %}}
{{% lectures/code %}}

``` r
gap <- seen - rebuilt
cells <- expand.grid(a = items, b = items)
cells$gap <- gap[cbind(cells$a, cells$b)]
cells <- cells[as.integer(cells$a) < as.integer(cells$b), ]
short <- setNames(
  c(paste0("D", 1:9), paste0("A", 1:7), paste0("S", 1:7)), items)
ggplot(cells, aes(a, b, fill = gap)) +
  geom_tile(colour = "white") +
  geom_vline(xintercept = c(9.5, 16.5), colour = "#484d54") +
  geom_hline(yintercept = c(9.5, 16.5), colour = "#484d54") +
  scale_fill_gradient2(low = "#8a4b00", mid = "#f2f2f2",
    high = "#0f7981", limits = c(-0.3, 0.3),
    breaks = c(-0.2, 0, 0.2)) +
  scale_x_discrete(labels = short) +
  scale_y_discrete(labels = short) +
  coord_equal() +
  labs(x = NULL, y = NULL, fill = "Gap") +
  theme(panel.grid.major = element_blank(),
        legend.key.width = unit(40, "pt"),
        axis.text = element_text(size = 13),
        axis.text.x = element_text(angle = 90, vjust = 0.5,
                                   hjust = 1))
```

``` r
mi <- modindices(fit3, sort. = TRUE)
print(format(head(mi[c("lhs", "op", "rhs", "mi", "sepc.all")], 5),
             digits = 2), row.names = FALSE)
```

          lhs op  rhs  mi sepc.all
     insomnia =~ phq3 328     0.62
         phq3 ~~ isi1 163     0.36
         isi1 ~~ isi2 124     0.34
         isi2 ~~ isi3 118     0.29
         isi1 ~~ isi5 109    -0.31

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
worst <- as.data.frame(as.table(seen - rebuilt))
worst <- worst[as.integer(worst$Var1) < as.integer(worst$Var2), ]
worst <- worst[order(-abs(worst$Freq)), ][1:8, ]
at <- cbind(as.character(worst$Var1), as.character(worst$Var2))
worst$pair <- paste(question[at[, 1]], question[at[, 2]],
                    sep = " +\n")
worst$pair <- factor(worst$pair, rev(worst$pair))
dots <- rbind(
  data.frame(pair = worst$pair, r = seen[at],
             who = "students' answers"),
  data.frame(pair = worst$pair, r = rebuilt[at],
             who = "model rebuilds"))
dots$who <- factor(dots$who, unique(dots$who))
ggplot(dots, aes(r, pair)) +
  geom_line(aes(group = pair), colour = "#484d54") +
  geom_point(aes(colour = who, shape = who), size = 3.5) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(limits = c(0.2, 0.7)) +
  labs(x = "Correlation", y = NULL, colour = NULL, shape = NULL) +
  theme(legend.location = "plot")
```

``` r
planned <- paste(three, "insomnia =~ phq3", sep = "\n")
fit3b <- cfa(planned, data = confirm, estimator = "MLR",
             std.lv = TRUE)
rbind(three = fit_row(fit3), with_phq3 = fit_row(fit3b))
```

                 chisq  df   cfi   tli rmsea   low  high  srmr
    three     1128.681 227 0.912 0.902 0.065 0.062 0.069 0.048
    with_phq3  935.062 226 0.931 0.922 0.058 0.054 0.062 0.042

``` r
standardizedSolution(fit3b)[c(3, 24), 1:4]
```

              lhs op  rhs est.std
    3  depression =~ phq3   0.270
    24   insomnia =~ phq3   0.539

{{% lectures/then %}}
Every fit measure, the whole grid of gaps, and the list of missing arrows
{{% /lectures/then %}}
{{% /lectures/code %}}

## The rival has its turn

Our note held a second drawing with three factors, the one found in the first
half. It has exactly as many arrows and arcs as ours.

{{% lectures/table id="tbl-rival" %}}

<div class="table-scroll">

| Theory                            |   CFI | RMSEA |  SRMR |
|:----------------------------------|------:|------:|------:|
| Three questionnaires              | 0.912 | 0.065 | 0.048 |
| Rival from the first half         | 0.930 | 0.058 | 0.043 |
| Questionnaires, sleep arrow added | 0.931 | 0.058 | 0.042 |

</div>

<!--slot-->
Table 2: Students, second half. One planned arrow draws level with the rival.
{{% /lectures/table %}}

The rival beats the theory we committed to. With our one allowed change, one
arrow more, the questionnaires catch up, and fit cannot separate the two in any
way that matters. We keep the questionnaires, with the sleep
question on both factors, for a reason that has nothing to do with fit. A clinic
adds up the PHQ-9, and nobody adds up our new grouping. That is a choice about
use, and the rival goes into the report beside it.

{{% lectures/code %}}

``` r
rival <- '
  low_mood =~ phq1 + phq2 + phq4 + phq5
  anxiety  =~ gad1 + gad2 + gad3 + gad4 + gad5 + gad6 + gad7 +
              phq6 + phq7 + phq8 + phq9
  insomnia =~ isi1 + isi2 + isi3 + isi4 + isi5 + isi6 + isi7 +
              phq3
'
fit_r <- cfa(rival, data = confirm, estimator = "MLR",
             std.lv = TRUE)
rbind(sheets = fit_row(fit3), rival = fit_row(fit_r),
      sheets_phq3 = fit_row(fit3b))
```

                   chisq  df   cfi   tli rmsea   low  high  srmr
    sheets      1128.681 227 0.912 0.902 0.065 0.062 0.069 0.048
    rival        940.781 227 0.930 0.922 0.058 0.054 0.062 0.043
    sheets_phq3  935.062 226 0.931 0.922 0.058 0.054 0.062 0.042

{{% /lectures/code %}}

## The temptation

"Why stop at one change?" asks the doctor. We could take the top suggestion, fit
again and ask again, ten times over. A tailor who alters a suit at every pinch
may end up fitting one body on one afternoon.

We ran this search twice, once in the whole second half and once in 250 students
drawn from it, about what a single clinic might collect. The search never looked
at the first half, so we could test the patched models there.

<figure id="fig-search">
<img src="figures/fig-search-1.svg" alt="Two panels of fit against the number of changes, 0 to 10. Searching in 1,594 students, the two lines climb together from about 0.91 to about 0.97. Searching in 250 students, the line for those students climbs steeply from about 0.86 to 0.94, while the line for students the search never saw climbs about half as much, from 0.92 to 0.96." loading="lazy">
<figcaption>Figure 4: Students. Fit after each change, where the search looked and where it never did.</figcaption>
</figure>
{{% lectures/walkthrough id="2" %}}
With 250 students, how much of the gain was luck?
<!--slot-->

1.  Among the 250 students it searched, ten changes lift the CFI.

    0.936 − 0.855 = 0.081

2.  Among students the search never saw, the same changes lift it less.

    0.962 − 0.919 = 0.043

3.  Divide what went missing by what was gained.

    (0.081 − 0.043) / 0.081 =
    47%

{{% lectures/result %}}

About 47% of the gain did
not carry over. It came from the accidents of those 250 people.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

By the luck of the draw, three factors fit these 250 much worse than they fit
the whole half, and the search set about repairing that luck. This is one draw, and
such changes can differ greatly from sample to sample.[^5]

Searched in all 1,594 students, CFI rises by
0.056 where we searched and by 0.047 in the
first half. Most of the gain carries over, so these misfits are mostly not
accidents. (Both halves come from one survey, so this says nothing about other
people.)

The doctor would take all ten changes. First look at what "depression" has
become.

{{% lectures/table id="tbl-meaning" %}}

<div class="table-scroll">

| Question           | Before | After | Anxiety |
|:-------------------|-------:|------:|--------:|
| Little interest    |   0.70 |  0.74 |    0.00 |
| Feeling a failure  |   0.70 |  0.29 |    0.45 |
| Slow or restless   |   0.55 |  0.28 |    0.29 |
| Death or self-harm |   0.40 |  0.02 |    0.39 |

</div>

<!--slot-->
Table 3: Loadings on depression before and after ten changes, and on anxiety after.
{{% /lectures/table %}}

Thoughts of death or self-harm now hardly load on the factor still called
depression, and load on anxiety instead. Feeling a failure and slow or restless
now lean on both, and only little interest stays put. The two factors also move
apart, their correlation falling from 0.86 to
0.81. Adding up the
PHQ-9 no longer matches what the model calls depression. These are the rival's
arrows. The rival stated them openly, while the patched model hides them under
the old name, fitting better all the time.

{{% lectures/code %}}

``` r
search <- function(data, steps = 10) {
  models <- three
  added <- character(0)
  for (i in 1:steps) {
    fit <- cfa(models[i], data = data, estimator = "MLR",
               std.lv = TRUE)
    top <- modindices(fit, sort. = TRUE, op = c("=~", "~~"))[1, ]
    added[i] <- paste(top$lhs, top$op, top$rhs)
    models[i + 1] <- paste(models[i], added[i], sep = "\n")
  }
  list(models = models, added = added)
}
```

``` r
big <- search(confirm)
set.seed(2020)
few <- confirm[sample(nrow(confirm), 250), ]
small <- search(few)
big$added
```

     [1] "insomnia =~ phq3" "isi2 ~~ isi3"     "isi1 ~~ isi2"     "phq3 ~~ isi1"    
     [5] "anxiety =~ phq6"  "isi5 ~~ isi6"     "phq8 ~~ gad5"     "anxiety =~ phq9" 
     [9] "isi1 ~~ isi5"     "anxiety =~ phq8" 

``` r
cfi_in <- function(model, data) {
  fit <- cfa(model, data = data, estimator = "MLR", std.lv = TRUE)
  fitMeasures(fit, "cfi.robust")[[1]]
}
steps <- c(0, 1, 2, 4, 6, 8, 10) # a few are enough to draw
track <- function(found, data, label) {
  models <- found$models[steps + 1]
  data.frame(search = label, step = steps,
    cfi = c(sapply(models, cfi_in, data),
            sapply(models, cfi_in, explore)),
    where = rep(c("searched", "never seen"), each = 7))
}
path <- rbind(
  track(big, confirm, "Searched in 1,594 students"),
  track(small, few, "Searched in 250 students"))
path$search <- factor(path$search, unique(path$search))
path$where <- factor(path$where, unique(path$where))
ggplot(path, aes(step, cfi, colour = where, linetype = where,
                 shape = where)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  facet_wrap(~search, ncol = 1) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(breaks = seq(0, 10, 2)) +
  labs(x = "Changes made", y = "Fit (CFI)",
       colour = NULL, linetype = NULL, shape = NULL)
```

``` r
fit_big <- cfa(big$models[11], data = confirm,
               estimator = "MLR", std.lv = TRUE)
lambda <- function(fit) unclass(lavInspect(fit, "std")$lambda)
phq <- paste0("phq", c(1, 6, 8, 9))
round(cbind(planned = lambda(fit3)[phq, "depression"],
            tuned = lambda(fit_big)[phq, "depression"],
            tuned_anx = lambda(fit_big)[phq, "anxiety"]), 2)
```

         planned tuned tuned_anx
    phq1    0.70  0.74      0.00
    phq6    0.70  0.29      0.45
    phq8    0.55  0.28      0.29
    phq9    0.40  0.02      0.39

``` r
round(c(planned = lavInspect(fit3, "cor.lv")[2, 1],
        tuned = lavInspect(fit_big, "cor.lv")[2, 1]), 2)
```

    planned   tuned 
       0.86    0.81 

{{% /lectures/code %}}

## Are anxiety and depression two things?

The two factors correlate at 0.86 (plausible values
0.83 to
0.89, a 95% confidence interval).
The two totals that a clinic
would add up correlate at only 0.76, because
every answer carries some noise. A total keeps the noise, and a factor
[sets it aside](/lectures/psychological-statistics/reliability/).

If the two were one thing, merging them would cost nothing. It does cost, since
CFI falls from 0.912 to 0.885. So
in these students, as these sheets measure them, depression and anxiety travel
very closely together and are not quite the same. That is no evidence of two
disorders, only that one group of questions cannot stand in for the other.

{{% lectures/deeper %}}
A general factor, and answers as ordered steps
<!--slot-->

The correlation of anxiety with low mood depends on the drawing: in the rival it
is 0.82. Our factors are also
questionnaires, each with its own sheet, and the sleep sheet has its own answer
options, so part of what keeps insomnia apart may be the paper.

The general factor comes in two forms. In a **second-order** model it sits above
the three factors. With three factors this is the same model written
differently, so the fit is identical and the data cannot choose. In a
**bifactor** model every question gets an arrow from the general factor, plus
one from its own questionnaire, and all factors are uncorrelated. That is 23
more arrows and no arcs; CFI is 0.923. In it the
depression factor keeps a clear loading on a few questions, such as little
interest and feeling tired. On others it has nothing left, or a loading below
zero: the general factor took it. Be slow to celebrate. In simulations with item
response models, close relatives of these, bifactor models showed a strong
tendency to fit almost any data.[^6]

"Several days" is not one unit of anything. With `ordered = TRUE`, `lavaan`
assumes a smooth hidden tendency behind each question, cut into the steps we
see, and fits with an estimator called **WLSMV**. More on ordered answers is in
[How Far Is "Often" from "Always"?](/lectures/psychological-statistics/ordinal/)

{{% lectures/table %}}
<div class="table-scroll">

| Theory               | CFI, scaled | CFI, robust |
|:---------------------|------------:|------------:|
| One distress         |       0.916 |       0.758 |
| Three questionnaires |       0.966 |       0.893 |

</div>
<!--slot-->
The same students, ordered answers (WLSMV).
{{% /lectures/table %}}

The loadings are higher, most of all for slow or restless, item 9 and waking too
early, where more than 8 students in 10 chose the lowest step. In simulations,
this kind of estimator recovers loadings better than MLR, above all with fewer
than five answer options.[^7] The PHQ-9 and GAD-7 have four.

Now the fit. The single factor that we rejected has a scaled CFI of
0.916, a touch above what three factors
reached with MLR, while the robust column of the same model says
0.758. Nothing about the students changed. A
study of the plain and scaled measures found that estimators of this kind give a
larger CFI and a smaller RMSEA than maximum likelihood, so that the old
cut-offs tend to miss misfit.[^8] The robust column is a newer correction.
Say which estimator you used and which column you read. Within WLSMV, three
factors still beat one. Never compare fit numbers from one method with those
from another.

{{% lectures/code %}}

``` r
ord <- function(model) {
  cfa(model, data = confirm, ordered = TRUE, std.lv = TRUE)
}
ord1 <- ord(one)
ord3 <- ord(three)
some <- c("phq8", "phq9", "gad3", "isi3")
# one arrow per item, so the sum of a row is its loading
round(cbind(MLR = rowSums(lambda(fit3)[some, ]),
            WLSMV = rowSums(lambda(ord3)[some, ])), 2)
```

          MLR WLSMV
    phq8 0.55  0.74
    phq9 0.40  0.66
    gad3 0.79  0.88
    isi3 0.44  0.62

``` r
m <- c("cfi.scaled", "cfi.robust", "rmsea.scaled",
       "rmsea.robust", "srmr")
round(rbind(one = fitMeasures(ord1, m),
            three = fitMeasures(ord3, m)), 3)
```

          cfi.scaled cfi.robust rmsea.scaled rmsea.robust  srmr
    one        0.916      0.758        0.094        0.147 0.087
    three      0.966      0.893        0.060        0.099 0.053

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
two <- paste(
  paste("mood =~", paste(items[1:16], collapse = " + ")),
  paste("insomnia =~", paste(items[17:23], collapse = " + ")),
  sep = "\n")
fit2 <- cfa(two, data = confirm, estimator = "MLR",
            std.lv = TRUE)
rbind(merged = fit_row(fit2), three = fit_row(fit3))
```

              chisq  df   cfi   tli rmsea   low  high  srmr
    merged 1396.608 229 0.885 0.873 0.074 0.071 0.078 0.054
    three  1128.681 227 0.912 0.902 0.065 0.062 0.069 0.048

``` r
higher <- paste(three,
  "general =~ depression + anxiety + insomnia", sep = "\n")
fit_h <- cfa(higher, data = confirm, estimator = "MLR",
             std.lv = TRUE)
bi <- paste(three,
  paste("general =~", paste(items, collapse = " + ")),
  sep = "\n")
fit_bi <- cfa(bi, data = confirm, estimator = "MLR",
              std.lv = TRUE, orthogonal = TRUE)
rbind(second_order = fit_row(fit_h), bifactor = fit_row(fit_bi))
```

                    chisq  df   cfi   tli rmsea   low  high  srmr
    second_order 1128.712 227 0.912 0.902 0.065 0.062 0.069 0.048
    bifactor     1018.793 207 0.923 0.906 0.064 0.060 0.068 0.044

``` r
round(lambda(fit_bi)[paste0("phq", c(1, 4, 6, 9)),
                     c("general", "depression")], 2)
```

         general depression
    phq1    0.65       0.39
    phq4    0.68       0.40
    phq6    0.71      -0.01
    phq9    0.44      -0.18

{{% lectures/then %}}
A general factor, and answers as ordered steps
{{% /lectures/then %}}
{{% /lectures/code %}}

## Both go in the report

Our structure held up tolerably, with one weak spot that we foresaw, others that
we did not, and a rival that does as well. "The model fits, so it is true" does
not follow. A good fit only means that the answers did not contradict
the drawing, and here other drawings fitted as well or better, each with its own
story.

{{% lectures/takeaway %}}

In the second half of the students, the three questionnaires we committed to held
tolerably (CFI 0.912, or 0.931
with the one arrow allowed in advance), and a rival drawn from the first half did
as well (0.930).

{{% /lectures/takeaway %}}

The report will therefore carry both drawings, the one we wrote down first with
its planned arrow and the rival beside it, and the note will show which was
which. All of this is about students. Our heart patients are older, live in
another country and may be tired for other reasons.

{{% lectures/deeper %}}
The table and the sentence for a paper
<!--slot-->

All models were fitted with MLR in the second half. One factor, three, the rival
and three with the sleep arrow were in our note. The two-factor and bifactor
models we thought of later, and a paper must say so.

<div class="table-scroll">

| Theory              |   CFI | RMSEA |  SRMR |
|:--------------------|------:|------:|------:|
| One factor          | 0.787 | 0.101 | 0.072 |
| Two: mood, insomnia | 0.885 | 0.074 | 0.054 |
| Three               | 0.912 | 0.065 | 0.048 |
| Rival               | 0.930 | 0.058 | 0.043 |
| Three, sleep arrow  | 0.931 | 0.058 | 0.042 |
| Bifactor            | 0.923 | 0.064 | 0.044 |

</div>

> In a random half of the sample (*n* = 1,594) we tested models
> specified in advance with lavaan 0.6-17
> (robust maximum likelihood). Three correlated factors fitted better than one
> (robust CFI 0.912 against
> 0.787). A grouping taken from the
> exploratory half, with PHQ-9 items 6 to 9 on anxiety and item 3 on insomnia,
> fitted better than the questionnaire model (CFI 0.930).
> Allowing the PHQ-9 sleep item to
> load on insomnia too, a change foreseen from the other half, gave CFI
> 0.931, TLI
> 0.922, RMSEA
> 0.058 (90% CI
> 0.054 to
> 0.062) and SRMR
> 0.042,
> χ²(226) = 935,
> *p* \< 0.001. Depression and anxiety factors correlated at
> 0.86.

A full report also gives all loadings, names the models thought of after seeing
the data, and says that no other changes were made to the reported ones.

{{% lectures/code %}}

``` r
rbind("one factor" = fit_row(fit1),
      "two (mood, insomnia)" = fit_row(fit2),
      "three" = fit_row(fit3),
      "rival from explore" = fit_row(fit_r),
      "three, phq3 twice" = fit_row(fit3b),
      "bifactor" = fit_row(fit_bi))
```

                            chisq  df   cfi   tli rmsea   low  high  srmr
    one factor           2394.752 230 0.787 0.766 0.101 0.097 0.105 0.072
    two (mood, insomnia) 1396.608 229 0.885 0.873 0.074 0.071 0.078 0.054
    three                1128.681 227 0.912 0.902 0.065 0.062 0.069 0.048
    rival from explore    940.781 227 0.930 0.922 0.058 0.054 0.062 0.043
    three, phq3 twice     935.062 226 0.931 0.922 0.058 0.054 0.062 0.042
    bifactor             1018.793 207 0.923 0.906 0.064 0.060 0.068 0.044

{{% /lectures/code %}}
{{% /lectures/deeper %}}

[^1]: Su, Z. (2023). *Data from: Temporal dynamics in psychological
    assessments* &#91;Dataset&#93;. Zenodo. <https://doi.org/10.5281/zenodo.10423537>.
    Licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
    [mind.csv](/lectures/data/mind.csv) is a random 4,000 of its 24,292
    students, left untidied on purpose.

[^2]: Rosseel, Y. (2012). lavaan: An R package for structural equation
    modeling. *Journal of Statistical Software*, 48(2).
    <https://doi.org/10.18637/jss.v048.i02>

[^3]: Hu, L., & Bentler, P. M. (1999). Cutoff criteria for fit indexes in
    covariance structure analysis: Conventional criteria versus new
    alternatives. *Structural Equation Modeling*, 6(1), 1-55.
    <https://doi.org/10.1080/10705519909540118>

[^4]: Marsh, H. W., Hau, K.-T., & Wen, Z. (2004). In search of golden rules.
    *Structural Equation Modeling*, 11(3), 320-341.
    <https://doi.org/10.1207/s15328007sem1103_2>

[^5]: MacCallum, R. C., Roznowski, M., & Necowitz, L. B. (1992). Model
    modifications in covariance structure analysis: The problem of
    capitalization on chance. *Psychological Bulletin*, 111(3), 490-504.
    <https://doi.org/10.1037/0033-2909.111.3.490>

[^6]: Bonifay, W., & Cai, L. (2017). On the complexity of item response
    theory models. *Multivariate Behavioral Research*, 52(4), 465-484.
    <https://doi.org/10.1080/00273171.2017.1309262>

[^7]: Rhemtulla, M., Brosseau-Liard, P. É., & Savalei, V. (2012). When can
    categorical variables be treated as continuous? *Psychological Methods*,
    17(3), 354-373. <https://doi.org/10.1037/a0029315>. Also Li, C.-H. (2016).
    Confirmatory factor analysis with ordinal data. *Behavior Research Methods*,
    48(3), 936-949. <https://doi.org/10.3758/s13428-015-0619-7>

[^8]: Xia, Y., & Yang, Y. (2019). RMSEA, CFI, and TLI in structural equation
    modeling with ordered categorical data: The story they tell depends on the
    estimation methods. *Behavior Research Methods*, 51(1), 409-428.
    <https://doi.org/10.3758/s13428-018-1055-2>
