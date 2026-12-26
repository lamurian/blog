---
title: Now Commit to It
description: >-
  Exploring one half of the students' answers gave three factors that did not
  follow the three questionnaires. In the other half we write theories down
  first and test them, with fit indices and the temptation to repair a model
  until it looks beautiful.
date: 2026-12-26T00:00:00.000Z
weight: 80
tags:
  - psychology
  - factor-analysis
  - lavaan
  - r
math: true
params:
  kind: lecture
---


"Write it down before you see the new patients," says the psychologist.

"They are students," says the doctor.

"Then practise on students," says the psychologist. "It is the habit that we
need."

The team has 23 questions: the PHQ-9 on depression, the GAD-7 on anxiety and
the seven questions of the Insomnia Severity Index (ISI) on sleep. The answers
come from students at a medical university in China in 2021, not from our heart
patients.[^1]

In [How Many Things Are We Asking?](/lectures/stats-in-psych/efa/) we searched
one random half of them, `explore`, for structure. We settled on three factors,
by judgement, and they were **not** the three questionnaires:

- **insomnia**: the seven ISI questions, and the PHQ-9's question on sleep;
- **anxiety**: the seven GAD-7 questions, with PHQ-9 questions 6 to 9 leaning
  there too;
- **low mood**: little interest, feeling down, tired and, weakly, appetite.

With five factors, most of the PHQ-9 came back together. Anyone can find a
structure by looking. The other half, `confirm`, is for choosing before we look.

## Open the other half

The cleaning is the one that every chapter with these students uses, explained
in [You Cannot Weigh Sadness](/lectures/stats-in-psych/constructs/).

Be exact about "new". `confirm` is not wholly untouched, since other chapters
use all the students. What it has not done is help to choose the models below.

Here is the note, written before the first model is run.

1.  Theory one: a single distress lies behind all 23 questions.
2.  Theory two, **the one we commit to**: three things, one for each
    questionnaire, correlated. The sheets were built this way, and their totals
    are what people add up and act on.
3.  A rival, taken from `explore`: each question goes where it loaded most. PHQ-9
    questions 6 to 9 move to anxiety, and the sleep question to insomnia.
4.  One change to theory two is allowed. The sleep question, `phq3`, may also
    belong to insomnia, because it sat there in `explore`.
5.  Judge them by how well they rebuild the correlations in `confirm`.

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

In exploratory factor analysis (EFA), every question may lean on every factor,
and the data settle how much. **Confirmatory factor analysis** (CFA) starts from
a drawing. We draw the arrows we commit to. Each arrow we leave out is a claim
that the link is exactly zero. A claim can be false, so the model can be wrong.

In <a href="#fig-paths" class="quarto-xref">Figure 1</a>, ovals are the things we cannot see (**factors**), squares are
questions (**items**), an arrow says "this answer depends on that factor", and
an arc says that two factors are correlated. Three items per questionnaire stand
for all of them.

<figure id="fig-paths">
<img src="figures/fig-paths-1.svg" alt="Two diagrams, each with three ovals for depression, anxiety and insomnia above nine squares for questions. In the top one, labelled EFA, arrows run from every oval to every square, a dense web. In the bottom one, labelled CFA, each oval has arrows to its own three squares only. Arcs join the ovals." loading="lazy">
<figcaption>Figure 1: The two kinds of factor analysis, drawn for 9 of the students’ 23 questions. Top: EFA, every arrow. Bottom: CFA, only the arrows we commit to.</figcaption>
</figure>
{{% lectures/code %}}

``` r
library(ggplot2)
panels <- c("EFA: every question may lean on every factor",
            "CFA: only the arrows we commit to")
items_9 <- data.frame(
  x = c(1:3, 4.5 + 0:2, 8 + 0:2),
  item = paste0(rep(c("phq", "gad", "isi"), each = 3), 1:3),
  factor = rep(1:3, each = 3))
ovals <- data.frame(x = c(2, 5.5, 9),
  name = c("Depression", "Anxiety", "Insomnia"))
arrows <- merge(data.frame(from = 1:3), items_9)
arrows$start <- ovals$x[arrows$from]
arrows <- rbind(
  cbind(arrows, panel = panels[1]),
  cbind(arrows[arrows$from == arrows$factor, ], panel = panels[2]))
arrows$panel <- factor(arrows$panel, panels)
angle <- seq(0, 2 * pi, length.out = 60)
shapes <- do.call(rbind, lapply(1:3, function(i) data.frame(
  factor = i, x = ovals$x[i] + 1.15 * cos(angle),
  y = 2 + 0.24 * sin(angle))))
ggplot(arrows) +
  geom_segment(aes(x = start, y = 1.74, xend = x, yend = 0.2),
    arrow = arrow(length = unit(6, "pt")), colour = "#484d54") +
  geom_polygon(data = shapes, aes(x, y, group = factor),
    fill = "white", colour = "#0f7981", linewidth = 1) +
  geom_text(data = ovals, aes(x, 2, label = name), size = 4.8) +
  geom_label(data = items_9, aes(x, 0, label = item),
    label.r = unit(0, "pt"), label.padding = unit(5, "pt"),
    size = 4.6) +
  annotate("curve", x = c(2, 5.5, 2), xend = c(5.5, 9, 9),
    y = 2.25, yend = 2.25, curvature = -0.3,
    colour = "#8a4b00") +
  facet_wrap(~panel, ncol = 1) +
  coord_cartesian(ylim = c(-0.2, 3.4), clip = "off") +
  theme_void(base_size = 14) +
  theme(strip.text = element_text(face = "bold"))
```

{{% /lectures/code %}}

## Tell R what you promised

The package `lavaan` reads the drawing as text.[^2] The sign `=~` means
"is measured by".

`MLR` is **robust maximum likelihood**. It treats the answers 0, 1, 2, 3 as
numbers, and corrects the test and the standard errors because such numbers are
far from a bell curve.

What is `std.lv`? A hidden thing has no unit: nobody has a kilogram of worry. We
must lend it one, in one of two ways. By default `lavaan` measures each factor
in the units of its first item, whose loading it fixes at 1. With
`std.lv = TRUE` the factor gets a standard deviation of 1, so that every item
gets its own loading and factor covariances are correlations.

In the first list `phq1` is missing, because it was fixed at 1. The chi-squared
is the same, so it is the same model. Only the ruler for the hidden thing
differs.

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

## Read it line by line

`summary(fit3, standardized = TRUE)` prints several screens. We pick the lines
that show each kind.

A **loading** is the strength of an arrow. `est` is in points of the item per
standard deviation of the factor, `se` is its standard error. `std.all` puts the
item in standard deviations too, and is the column to read. For `gad3`, worrying
too much, it is 0.79:
a strong arrow. For `isi3`, waking too early, it is only
0.44.

`phq9` asks about thoughts of being better off dead or of hurting oneself.
95 of these 1,594
students answered above 0. In a real clinic such an answer is followed up by a
person the same day. Its loading is low partly because nearly everyone gives
the same answer, which leaves little to correlate.

The first block holds the **factor correlations**. Depression and anxiety stand
at 0.86, which is very high. The second block
is the **uniqueness** of an item: the share of its differences that its factor
leaves unexplained, here 1 minus the squared loading. For `phq9` it is
0.84. Most of what that answer
does has nothing to do with the common factor.

{{% lectures/code %}}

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

{{% /lectures/code %}}

## Can the model rebuild what we saw?

A factor model is a recipe for correlations. For two items of one factor, it
says: multiply their loadings. For items of two factors: loading times factor
correlation times loading. Compare what was seen with what the recipe rebuilds.

The first two pairs come out a little low, by less than 0.1. The third is far
off: `phq3`, trouble
with sleep, and `isi1`, trouble falling asleep, correlate at
0.65, and the model can only manage
0.38. It has no arrow that could do
more.

There are 23 items and so 253 correlations. **Fit** measures say how well they
are all rebuilt. `lavaan` offers most of them three times: plain, `.scaled` and
`.robust`. We read the robust ones, `cfi.robust`, `tli.robust` and
`rmsea.robust`, and the one `srmr`.

- **Chi-squared** tests whether the model is exactly right. If it were, a misfit
  as large as 1129 on
  227 degrees of freedom would practically never happen by
  chance. No model of 23 answers is exactly right, and with
  1,594 students the test notices. It
  rejects both models.
- **CFI** places our model between a hopeless one, in which no item correlates
  with any other (0), and one without detectable misfit (1).
- **TLI** makes the same comparison and charges more for extra arrows.
- **RMSEA** is misfit for each degree of freedom, where 0 is best. `low` and
  `high` are its 90% interval.
- **SRMR** is roughly the typical gap between a seen and a rebuilt correlation.

Three factors beat one clearly: CFI 0.912
against 0.787, RMSEA
0.065 against
0.101. One distress does not rebuild these
answers.

Are three factors good enough? The famous numbers come from a simulation study by Hu and
Bentler: CFI and TLI close to 0.95, RMSEA close to 0.06, SRMR close to
0.08.[^3] Ours passes on SRMR, misses RMSEA by a little and misses CFI and TLI
by more. Marsh and others warn against treating these numbers as golden rules.
They found that many wrong models in that study fitted well enough to be called
acceptable, and that the indices did better at comparing nested models, as we
just did.[^4] Call this a lukewarm fit: far better than one factor, and not
good enough to stop looking.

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

## Where does it hurt?

One number cannot say what is wrong. The **residual correlations** can: seen
minus rebuilt, one for every pair.

<figure id="fig-resid">
<img src="figures/fig-resid-1.svg" alt="A triangular grid of the 23 items against each other, mostly pale. The darkest cell, 0.27, is between phq3 and isi1. phq3 also has positive gaps with other insomnia items. There are smaller gaps between neighbouring insomnia items and between phq8 and gad5." loading="lazy">
<figcaption>Figure 2: Students, confirm half. Seen minus rebuilt correlation for each pair of items in the three-factor model. Numbers are printed where the gap is 0.09 or more.</figcaption>
</figure>

The dark spot is `phq3` with the insomnia items. There are smaller ones among
the insomnia items themselves, and between `phq8` (moving slowly or restlessly)
and `gad5` (restlessness), two questions that use nearly the same idea.

`lavaan` can also list the missing arrows. A **modification index** estimates
how much the (unscaled) chi-squared would drop if one thing that we fixed at
zero were set free.

`=~` proposes a new arrow from a factor. `~~` proposes that two items share
something besides their factors. `sepc.all` is the expected size of the new
value in standardised units.

At the top stands `insomnia =~ phq3`, the change that our note allowed.

CFI rises to 0.931 and RMSEA falls to
0.058. The sleep question now leans
0.54 on insomnia and
0.27 on depression. This
one we predicted. The rest of the list we did not.

{{% lectures/code %}}

``` r
gap <- seen - rebuilt
cells <- expand.grid(a = items, b = items)
cells$gap <- gap[cbind(cells$a, cells$b)]
cells <- cells[as.integer(cells$a) < as.integer(cells$b), ]
ggplot(cells, aes(a, b, fill = gap)) +
  geom_tile(colour = "white") +
  geom_text(data = cells[abs(cells$gap) >= 0.09, ],
    aes(label = sprintf("%.2f", gap)), size = 2.8) +
  geom_vline(xintercept = c(9.5, 16.5), colour = "#484d54") +
  geom_hline(yintercept = c(9.5, 16.5), colour = "#484d54") +
  scale_fill_gradient2(low = "#8a4b00", mid = "#f2f2f2",
    high = "#0f7981", limits = c(-0.3, 0.3),
    breaks = c(-0.2, 0, 0.2)) +
  coord_equal() +
  labs(x = NULL, y = NULL, fill = "Seen minus rebuilt") +
  theme(panel.grid.major = element_blank(),
        legend.key.width = unit(40, "pt"),
        axis.text.x = element_text(angle = 90, vjust = 0.5))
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

{{% /lectures/code %}}

## The rival has its turn

Our note held a second drawing with three factors, the one from `explore`. It
has exactly as many arrows and arcs as the questionnaire model.

The rival beats the theory that we committed to: CFI
0.930 against
0.912. With our one allowed change the
questionnaire model draws level, at
0.931, using one arrow more. Fit cannot
separate these two in any way that matters.

We keep the questionnaires, with `phq3` on both, for a reason that is not fit:
a clinic adds up the PHQ-9, not our new grouping. That is a choice about use,
and the rival goes into the report beside it.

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

So why stop at one change? Take the top suggestion, refit, ask again, ten times,
starting from the questionnaire model. This is the naive way to a beautiful fit,
and it is easy to program.

We ran the search twice: in all of `confirm`, and in 250 students drawn from it,
about what a single clinic might collect.

Now the test that matters. The search never used
`explore`. Fit every model of both searches there as well.

<figure id="fig-search">
<img src="figures/fig-search-1.svg" alt="Two panels of CFI against the number of additions, 0 to 10. Searching in 1,594 students, the two lines climb together from about 0.91 to about 0.97. Searching in 250 students, the solid line for those students climbs steeply from about 0.86 to 0.94, while the dashed line for the explore half climbs about half as much, from 0.92 to 0.96." loading="lazy">
<figcaption>Figure 3: Students. Robust CFI after each added parameter, in the data where the search was made and in the explore half, which the search did not use.</figcaption>
</figure>

With 250 students, CFI rises by 0.081 among them and by
only 0.043 among students the search had not seen.
About 47% of the gain did not carry
over: it came from the accidents of those 250 people. Look where their line starts: by the luck of the draw,
three factors fit them much worse than they fit everybody, and the search set
about repairing that luck. This is one draw. MacCallum and others showed
that such changes can differ greatly from sample to sample.[^5]

With 1,594 students the story is different,
and more interesting. CFI rises by 0.056 where we
searched and by 0.047 in the other half. Most of the
gain carries over, so these misfits are mostly not accidents of this half. (Both
halves come from one survey, so this says nothing about other people.)

So take the ten changes and be happy? Look at what "depression" has become.

In the tuned model, thoughts of death or self-harm (`phq9`) hardly load on the
factor still called depression, and load on anxiety instead. Feeling a failure
(`phq6`) and moving slowly or restlessly (`phq8`) now lean on both. Little
interest (`phq1`) stayed put. The correlation of depression with anxiety fell
too. A sum of the PHQ-9 no longer matches the thing that the model calls by its
name. The fit improved, and the meaning moved.

These three new arrows are no mystery, because the rival has them too. Here it
returns by the back door. As a rival it was stated openly. Inside a patched
model it hides under the old name.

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
    where = rep(c("where we searched", "explore half"), each = 7))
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
  facet_wrap(~search) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  scale_x_continuous(breaks = seq(0, 10, 2)) +
  labs(x = "Parameters added", y = "Robust CFI",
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

They correlate at 0.86 between factors. The
sum scores in `confirm` correlate at
0.76. The factor figure is higher
because it sets measurement error aside, a theme of
[Ask Again Tomorrow](/lectures/stats-in-psych/reliability/). If the two were one
thing, merging them would cost nothing. Try it.

It costs: CFI falls to 0.885. The 95%
interval of the correlation runs from
0.83 to
0.89, short of 1. In
plain words: among these students, depression and anxiety, as these sheets
measure them, travel very closely together, yet they are not quite the same. It does not show that there are two
disorders. It shows that two groups of questions are not interchangeable. And
the number depends on the drawing: in the rival, low mood and anxiety correlate
at 0.82. Our factors are
also questionnaires, each with its own sheet, and the sleep sheet has its own
answer options. Part of what keeps insomnia apart may be the paper.

A colleague proposes a **general factor** of distress, in one of two forms. In a
**second-order** model it sits above the three factors. In a **bifactor** model
every item gets an arrow from it, plus one from its own questionnaire factor,
and all factors are uncorrelated.

The second-order model fits exactly as well as three correlated factors. With
three factors it is the same model written differently, so the data cannot
choose. The bifactor model fits a little better than three factors, with 23
more arrows and no arcs, and still less well than the rival or our single
planned arrow. In
it, the depression factor keeps a clear loading on a few items, such as `phq1`
and `phq4` (tired). On others it has nothing left, or a loading below zero: the
general factor took it. Be slow to celebrate. In simulations with item response
models, close relatives of these, bifactor models showed a strong tendency to
fit almost any data.[^6]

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

{{% /lectures/code %}}

## But the answers are not numbers

"Several days" is not one unit of anything. `ordered = TRUE` tells `lavaan` that
the answers are only steps in order. It assumes a smooth hidden tendency behind
each item, cut into the steps we see, and fits with an estimator called
**WLSMV**. More on ordered answers is in
[How Far Is "Often" from "Always"?](/lectures/stats-in-psych/ordinal/)

The loadings are higher, most of all for `phq8`, `phq9` and `isi3`, where more
than 8 students in 10 chose the lowest step. In simulations, this kind of estimator recovers loadings better
than MLR, above all with fewer than five answer options.[^7] Our PHQ-9 and
GAD-7 items have four.

Now the fit. The single factor that we rejected has a scaled CFI of
0.916, a touch above what three
factors reached with MLR. The robust column of the same model says
0.758. Nothing about the students
changed. A study of the plain and scaled indices found that estimators of this
kind give a larger CFI and a smaller RMSEA than maximum likelihood, so that the
old cut-offs tend to miss misfit.[^8] The robust column is a newer correction.
Do not compare fit indices across estimators, and say which you used and which
column you read. Within WLSMV, three factors still beat one.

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

## What goes in the paper

A table lets the reader compare the models that you ran, including the ones
that lost. All are MLR, in `confirm`. Models one, three, rival and "phq3 twice"
were in our note. The other two we thought of later, and the paper must say so.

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

The common misreading is "the model fits, so it is true". We have just seen
other models of the same answers fit as well or better, with different
stories: the rival, a second-order model, a bifactor model, a model patched ten
times. A
good fit means that the data did not contradict the drawing. Other drawings may
survive too.

We wrote down a structure and it held up, not brilliantly, with one weak spot
that we foresaw, others that we did not, and a rival that does as well. It holds in students. The clinic
treats heart patients, who are older and in another
country, and who may be tired for other reasons. Does a question mean the same to a person with a heart condition?
The next chapter asks, with answers from adults in the United States:
[The Same Question, Another Person](/lectures/stats-in-psych/invariance/).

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
