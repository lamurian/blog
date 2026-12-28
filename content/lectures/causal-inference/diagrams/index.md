---
title: Reading the Arrows
description: >-
  The health officer adjusts for every column in the file, to be safe, and the
  effect disappears. A drawing of what causes what says which columns to hold
  still and which to leave alone.
date: 2022-05-07T00:00:00.000Z
weight: 20
tags:
  - causal-inference
  - confounding
  - r
math: true
aliases:
  - /lectures/causal/diagrams/
  - /lectures/causal/diagrams/slide/
params:
  kind: lecture
---


The director of the heart clinic, who signs for its money, has been asked to pay
for a second walking group and wants to know first what the first one does. Written the way of [What If We Did?](/lectures/causal-inference/question/), the
question is how much
lower blood pressure would be after a year if people joined the group than if the same people did not.

The health officer, who looks after the whole district, has a habit for questions like this. "I put every column of the file
into the model, to be safe," says the health officer. To **adjust** for
something, or to hold it still, is to compare people who are alike in it, as with
age in
[The Smokers Looked Fine](/lectures/community-epidemiology/confounding/).

No real file can mark that habit, since none says what the true effect was. So we build a **practice world**. A program makes 4,000
people who live by rules that we wrote, and in it joining lowers the upper number
of the blood pressure by 5 mm Hg (millimetres of mercury) after a
year. Nothing in it says what walking does for anybody real.

Compared plainly, joiners ended 7.5 mm Hg lower. That is too
much, because they were younger and younger people have lower pressure anyway.
With every column held still, as the health officer would have it, there is
almost no fall. The values that the data leave plausible run from a fall of
0.6 mm Hg to a rise of
0.8 (a 95% confidence interval). More adjusting
gave a worse answer, so we need a way to tell the columns apart.

{{% lectures/code %}}

``` r
walking_world <- function(n = 4000, join = NULL, further = 0) {
  age <- round(runif(n, 40, 75))
  worry <- rbinom(n, 1, 0.5)  # not in the file
  family <- rbinom(n, 1, 0.5) # not in the file
  cuff <- rbinom(n, 1, 0.05 + 0.45 * worry + 0.45 * family)
  distance <- round(runif(n, 0.2, 4), 1) # km to the park
  salt <- round(rnorm(n, 9, 2), 1)       # g a day
  chance <- plogis(-0.07 * (age - 57) - 1.6 * (worry - 0.5) -
                     (distance + further - 2))
  walk <- as.numeric(runif(n) < chance)
  if (!is.null(join)) walk <- rep(join, n) # we decide for all
  weight <- round(80 - 4 * walk + rnorm(n, 0, 8), 1)
  sbp <- round(135 - 2 * walk + 0.75 * (weight - 80) +
    0.6 * (age - 57) + 12 * (family - 0.5) +
    2.5 * (salt - 9) + rnorm(n, 0, 8))
  visit <- as.numeric(runif(n) <
    plogis(-0.5 - 0.9 * walk + 0.1 * (sbp - 135)))
  data.frame(age, distance, salt, cuff, walk, weight, visit, sbp)
}
set.seed(2022) # every person here is invented
d <- walking_world()
head(d, 4)
```

      age distance salt cuff walk weight visit sbp
    1  69      1.3 11.2    1    0   75.8     1 148
    2  63      3.3  9.5    0    0   87.7     1 149
    3  44      3.1  8.0    1    0   81.7     0 124
    4  59      2.5  8.1    1    0   72.6     1 130

``` r
# the same million people, with everybody in the group, then nobody
world <- function(...) {
  set.seed(1)
  mean(walking_world(1e6, ...)$sbp)
}
truth <- world(join = 1) - world(join = 0)
per_km <- world(further = 1) - world() # each km further away
round(c(joining = truth, one_km_further = per_km), 2)
```

           joining one_km_further 
             -5.00           0.82 

``` r
effect <- function(held, data = d) {
  m <- lm(reformulate(c("walk", held), "sbp"), data)
  c(estimate = coef(m)[["walk"]],
    low = confint(m)["walk", 1], high = confint(m)["walk", 2])
}
sets <- list(
  "Nothing" = NULL,
  "Age" = "age",
  "Age, salt" = c("age", "salt"),
  "Age, distance" = c("age", "distance"),
  "Age, cuff" = c("age", "cuff"),
  "Age, weight" = c("age", "weight"),
  "Age, extra visit" = c("age", "visit"),
  "Everything" = c("age", "salt", "distance",
                   "cuff", "weight", "visit"))
res <- t(sapply(sets, effect))
round(res, 2)
```

                     estimate   low  high
    Nothing             -7.55 -8.41 -6.68
    Age                 -4.95 -5.76 -4.14
    Age, salt           -4.69 -5.44 -3.95
    Age, distance       -5.04 -5.93 -4.15
    Age, cuff           -4.38 -5.18 -3.59
    Age, weight         -2.06 -2.81 -1.32
    Age, extra visit    -2.32 -3.06 -1.58
    Everything           0.11 -0.57  0.78

{{% /lectures/code %}}

## Arrows, and three ways to meet

An arrow from one thing to another says that changing the first may change the
second. Such a drawing is a **causal diagram**, and the
[The Smokers Looked Fine](/lectures/community-epidemiology/confounding/)
showed three small ones.[^1]

A **path** is any route from one thing to another along the arrows, and you may
walk against them. A link between two columns can travel along a path, as a
draught crosses a house. Each thing on the way is a door, and how it stands
depends on how the two arrows meet there.

- In a **chain**, such as joining → weight → pressure, the arrows pass through.
  The door is open, and holding weight still shuts it.
- In a **fork**, such as joining ← age → pressure, both arrows leave the middle.
  The door is open again, and holding age shuts it.
- In a **collider**, such as joining → clinic visit ← pressure, both arrows
  arrive. The door is *shut*, and holding the visit still opens it.

One shut door **blocks** a path. With all its doors open, the path is **open**.

<a href="#fig-junctions" class="quarto-xref">Figure 1</a> tries the rules on three small **simulated** worlds.

<figure id="fig-junctions">
<img src="figures/fig-junctions-1.svg" alt="Three scatter plots. Fork and chain look alike: the dashed line through everybody rises, while the two solid lines within the groups are flat. Collider: the dashed line is flat, while both solid lines fall." loading="lazy">
<figcaption>Figure 1: Simulated, 600 points each. The dashed line is everybody, and each solid line is one group of the middle thing.</figcaption>
</figure>

In the top two, the first and last go together among everybody, and not within a
group of the middle thing. The two pictures are so alike that these three columns
alone could never tell a fork from a chain. At the bottom it is the other way
round.

{{% lectures/code %}}

``` r
junction <- function(kind, n) {
  if (kind == "fork") {          # first <- middle -> last
    m <- rbinom(n, 1, 0.5)
    a <- 2 * m - 1 + rnorm(n)
    y <- 2 * m - 1 + rnorm(n)
  } else if (kind == "chain") {  # first -> middle -> last
    a <- sample(c(-1, 1), n, TRUE) + rnorm(n)
    m <- rbinom(n, 1, plogis(2 * a))
    y <- 2 * m - 1 + rnorm(n)
  } else {                       # first -> middle <- last
    a <- rnorm(n)
    y <- rnorm(n)
    m <- as.numeric(a + y + rnorm(n, 0, 0.5) > 0)
  }
  data.frame(kind, a, m, y)
}
# slope of the last on the first, the middle free or held still
slopes <- function(kind) {
  s <- junction(kind, 1e5)
  c(free = coef(lm(y ~ a, s))[["a"]],
    held = coef(lm(y ~ a + m, s))[["a"]])
}
set.seed(7)
three <- sapply(c("fork", "chain", "collider"), slopes)
round(three, 2)
```

         fork chain collider
    free  0.5   0.5      0.0
    held  0.0   0.0     -0.4

``` r
library(ggplot2)
titles <- c(fork = "Fork: the middle drives both",
            chain = "Chain: first \u2192 middle \u2192 last",
            collider = "Collider: both drive the middle")
set.seed(8) # all simulated
pts <- do.call(rbind, lapply(names(titles), junction, n = 600))
pts$panel <- factor(titles[pts$kind], titles)
pts$middle <- ifelse(pts$m == 1, "Middle: yes", "Middle: no")
ggplot(pts, aes(a, y)) +
  geom_point(aes(colour = middle, shape = middle), alpha = 0.35) +
  geom_smooth(method = "lm", se = FALSE, colour = "#161c26",
              linetype = "dashed") +
  geom_smooth(aes(colour = middle), method = "lm", se = FALSE,
              linewidth = 1.3) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_shape_manual(values = c(17, 16)) +
  facet_wrap(~panel, ncol = 1) +
  labs(x = "First thing", y = "Last thing",
       colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## Five paths from the group to the pressure

Now the whole practice world. Age sways who joins, and raises pressure. Living far from the
park keeps people from joining. Salt raises pressure. Joining takes off weight, and
lowers pressure through weight and in other ways. A month after the last reading
some people are back at the clinic: more of those with a high reading, fewer of
the walkers.

Before the start, some people owned a blood pressure cuff for use at home. Worried
people buy them, and so do people whose parents had high pressure. Worry also
keeps people out of the group, and a family history raises pressure. Neither is in
the file.

<figure id="fig-world">
<img src="figures/fig-world-1.svg" alt="A causal diagram. An arrow runs from Walking group to Blood pressure, and a second route runs through Weight. Age points to both. Distance points to Walking group, Salt to Blood pressure. Walking group and Blood pressure both point to Extra visit. Unrecorded Worry points to Walking group and Home cuff; unrecorded Family history points to Home cuff and Blood pressure." loading="lazy">
<figcaption>Figure 2: The rules of the practice world (simulated). Grey boxes with dashed arrows are not in the file.</figcaption>
</figure>

Paths that follow the arrows from the group to pressure *are* what joining does:
keep them open. A path that starts with an arrow coming *into* the group is
a **back door**, a link that joining had no hand in. Shut those.

{{% lectures/walkthrough id="1" %}}
Which paths are open?
<!--slot-->

1.  Two routes from the group to pressure follow the arrows.

    group → pressure

    group → weight → pressure

2.  Three are detours.

    group ← age → pressure

    group → visit ← pressure

    group ← worry → cuff ← family → pressure

3.  Hold nothing still. The age path is a fork, so it is open. The visit and the
    cuff are colliders, so those two are blocked.

    Both real paths and age are open.

4.  Hold age still. That shuts the fork.

    Only the two real paths are open.

5.  Hold everything still. Weight shuts a real path. The visit and the cuff open
    two detours.

    Open are the direct path and the detours by visit and cuff.

{{% lectures/result %}}

Holding age still, and nothing else, leaves open exactly the two paths by which
joining works.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

This is the **back-door rule**. Hold still a set of columns that blocks every back
door, and hold nothing that joining itself changes. A collider needs no holding,
because it blocks by being left alone.

{{% lectures/deeper %}}
The rule in full, and a function that reads the drawing
<!--slot-->

A path is **blocked** by a set of held columns if it has a chain or fork whose
middle is in the set, or a collider that is not in the set and has nothing
*downstream* of it in the set. Downstream means reachable by following arrows.
When every path between two things is blocked, they are **d-separated**: the
drawing says they are unrelated among people alike in the held columns.[^2]

A set \(L\) meets the back-door rule for a treatment \(A\) and an outcome \(Y\)
if \(L\) contains nothing downstream of <span class="lc-nowrap">\(A\),</span> and blocks every path from \(A\)
to \(Y\) that begins with an arrow into <span class="lc-nowrap">\(A\).</span> Then

$$E[Y^a] = \sum_l E[Y \mid a, l] \, P(l),$$

where \(l\) runs over the kinds of people that \(L\) makes: the average outcome
with everybody given treatment \(a\) is the standardised average of
[If They Had Not Quit](/lectures/statistics/causal/). It also needs everybody to
have some chance of either choice, and "joining" to mean one thing.

The rules are short enough to program in base R. `after()` collects what is
downstream, `all_paths()` walks the drawing in both directions, and `is_open()`
tries each door.

Which sets of earlier columns pass the back-door rule? Try all of them.

Of the 16 sets, 4 pass: age; age + distance; age + salt; age + distance + salt. Every one holds
age, and none holds the cuff. Listing all paths is
fine for a drawing of this size. For large ones the number of paths grows fast,
and dedicated software does better.

{{% lectures/code %}}

``` r
into <- function(a, b) any(edges$from == a & edges$to == b)
after <- function(x) { # everything downstream of x
  kids <- edges$to[edges$from == x]
  unique(c(kids, unlist(lapply(kids, after))))
}
all_paths <- function(from, to, seen = from) {
  if (from == to) return(list(seen))
  near <- c(edges$to[edges$from == from],
            edges$from[edges$to == from])
  unlist(lapply(setdiff(near, seen), function(v) {
    all_paths(v, to, c(seen, v))
  }), recursive = FALSE)
}
is_open <- function(path, held = NULL) {
  for (i in seq_along(path)[-c(1, length(path))]) {
    v <- path[i]
    if (into(path[i - 1], v) && into(path[i + 1], v)) { # collider
      if (!any(c(v, after(v)) %in% held)) return(FALSE)
    } else if (v %in% held) return(FALSE)
  }
  TRUE
}
write_path <- function(p) {
  tip <- sapply(seq_along(p)[-1], function(i) {
    if (into(p[i - 1], p[i])) "->" else "<-"
  })
  paste(c(rbind(p[-length(p)], tip), p[length(p)]),
        collapse = " ")
}
paths <- all_paths("walk", "sbp")
for (p in paths) {
  cat(write_path(p), "\n  nothing held:", is_open(p),
      "  age held:", is_open(p, "age"), "\n")
}
```

    walk -> sbp 
      nothing held: TRUE   age held: TRUE 
    walk -> weight -> sbp 
      nothing held: TRUE   age held: TRUE 
    walk -> visit <- sbp 
      nothing held: FALSE   age held: FALSE 
    walk <- age -> sbp 
      nothing held: TRUE   age held: FALSE 
    walk <- worry -> cuff <- family -> sbp 
      nothing held: FALSE   age held: FALSE 

``` r
back <- Filter(function(p) into(p[2], p[1]), paths)
early <- c("age", "distance", "salt", "cuff")
choices <- expand.grid(rep(list(c(FALSE, TRUE)), 4))
pass <- apply(choices, 1, function(pick) {
  !any(sapply(back, is_open, held = early[pick]))
})
good <- apply(choices[pass, ], 1,
  function(pick) paste(early[pick], collapse = " + "))
unname(good)
```

    [1] "age"                   "age + distance"        "age + salt"           
    [4] "age + distance + salt"

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
edges <- read.table(header = TRUE, text = "
  from      to
  walk      sbp
  walk      weight
  weight    sbp
  age       walk
  age       sbp
  walk      visit
  sbp       visit
  distance  walk
  salt      sbp
  worry     walk
  worry     cuff
  family    cuff
  family    sbp")
```

``` r
at <- data.frame(
  row.names = c("walk", "sbp", "age", "worry", "family",
                "cuff", "distance", "salt", "weight", "visit"),
  label = c("Walking\ngroup", "Blood\npressure", "Age", "Worry",
            "Family\nhistory", "Home\ncuff", "Distance", "Salt",
            "Weight", "Extra\nvisit"),
  x = c(1, 3, 2, 1, 3, 2, 0, 4, 2, 2),
  y = c(1.6, 1.6, 2.35, 4, 4, 3.2, 2.7, 2.7, 0.8, -0.1))
at$hidden <- rownames(at) %in% c("worry", "family")
p <- at[edges$from, ]
q <- at[edges$to, ]
# stop each arrow short of the two boxes
cut_off <- pmin(0.38 / abs(q$x - p$x), 0.27 / abs(q$y - p$y))
seg <- data.frame(
  x = p$x + cut_off * (q$x - p$x), y = p$y + cut_off * (q$y - p$y),
  xend = q$x - cut_off * (q$x - p$x),
  yend = q$y - cut_off * (q$y - p$y), hidden = p$hidden)
ggplot(at, aes(x, y)) +
  geom_segment(data = seg,
    aes(xend = xend, yend = yend, linetype = hidden),
    colour = "#484d54",
    arrow = grid::arrow(length = grid::unit(7, "pt"),
                        type = "closed")) +
  geom_label(aes(label = label, fill = hidden), lineheight = 0.9) +
  scale_fill_manual(values = c("white", "#dadbdb")) +
  scale_linetype_manual(values = c("solid", "dashed")) +
  coord_cartesian(xlim = c(-0.3, 4.3), ylim = c(-0.35, 4.25)) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(), legend.position = "none",
        panel.grid.major = element_blank())
```

{{% lectures/then %}}
The rule in full, and a function that reads the drawing
{{% /lectures/then %}}
{{% /lectures/code %}}

## Age is enough

According to the drawing, holding age still should find the truth. <a href="#fig-sets" class="quarto-xref">Figure 3</a> reads
the file eight ways, each time holding a different set of columns still with a
[regression model](/lectures/biostatistics/glm/).

<figure id="fig-sets">
<img src="figures/fig-sets-1.svg" alt="Eight estimates with intervals and a dashed line at minus 5. Age alone, age with salt and age with distance lie close to the line. Nothing held lies well to the left of it. Age with cuff lies a little right, age with weight and age with extra visit far right, and everything held is at zero." loading="lazy">
<figcaption>Figure 3: Practice world (simulated). The estimated effect of joining, with 95% intervals, by what is held still. The dashed line is the truth.</figcaption>
</figure>
{{% lectures/keynumber %}}
5.0
<!--slot-->

mm Hg is the fall we find with age alone held still (95% confidence
interval 4.1 to 5.8). The rules of this world say
5.

{{% /lectures/keynumber %}}

Holding weight as well as age leaves only
2.1 mm Hg, because losing weight is part of how the group
works and we told the model to ignore that part.

Holding the extra visit instead leaves 2.3. The visit
comes after everything, so it has caused nothing here, yet it spoils the answer.
It is a collider. Walkers seldom come back, so those who *did* tended to have high readings. Among people alike in the visit, walking looks weaker than it is.

{{% lectures/takeaway %}}

A model that holds everything makes both mistakes, and a third one with the
home cuff. Together they cancel the whole effect, where age alone found
5.0 mm Hg.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
Chance or bias? The same world a thousand times
<!--slot-->

One simulated file could be unlucky. So we make 1,000 files and repeat each
reading. Each model adds straight-line terms, which is how we built this world.
With real data that is one more assumption to check.

{{% lectures/table %}}
<div class="table-scroll">

| Held still       | Average | Spread |
|:-----------------|--------:|-------:|
| Nothing          |    -8.0 |   0.45 |
| Age              |    -5.0 |   0.42 |
| Age, salt        |    -5.0 |   0.38 |
| Age, distance    |    -5.0 |   0.46 |
| Age, cuff        |    -4.3 |   0.41 |
| Age, weight      |    -2.0 |   0.38 |
| Age, extra visit |    -2.3 |   0.39 |
| Everything       |     0.1 |   0.34 |

</div>
<!--slot-->
Average and standard deviation of 1,000 estimates from simulated files, in mm Hg. Truth −5.
{{% /lectures/table %}}

Age alone averages −5.02, as do the other sets that pass, or
nearly. Those that fail miss by about the same amount file after file, so more people would only make us surer of a
wrong number.

**What salt and distance do.** Salt and distance are not needed, but they change the doubt. Salt explains some of why
pressures differ, and the interval narrows: from 0.81 mm Hg
either way with age alone to 0.74. Distance explains
who joined, which leaves less contrast to learn from, and the interval widens to
0.89.[^3] With a hidden cause at work, holding distance can also enlarge the bias.

**Taking an effect apart.** [What Carries the Effect?](/lectures/psychological-statistics/path/) shows how it
is done, and how easily it goes wrong.

**When the drawing is unsure.** A real column may sit in an M and also be a
common cause. Ding and Miratrix worked through such mixtures in straight-line
models.[^4] The M bias tended to be small beside confounding, and they
suggest that holding a column from before the treatment is generally the better
mistake. So leave the cuff alone when you are confident that it causes neither
joining nor pressure, not merely because an M can be drawn.

**Why a cause of the outcome helps and a cause of the treatment hurts.** In a
straight-line model the error of the effect's estimate is, roughly,

$$SE \approx \frac{\sigma}{sd(A) \sqrt{n \, (1 - R^2)}}$$

where \(\sigma\) is what the model leaves unexplained in the outcome, and \(R^2\)
is how well the held columns predict who joins. Salt makes \(\sigma\) smaller.
Distance makes \(R^2\) larger.

**A worse harm from distance.** Add a cause of both joining and pressure that
nobody records. Now no set passes. Holding distance then makes the bias larger:
it removes a harmless reason for joining and leaves the hidden one with a greater
share.

The truth is again <span class="lc-nowrap">\(-5\).</span> Without distance the estimate is
−8.4, and with it −10.0.
The sizes depend on the numbers we chose; here distance drives joining hard.

{{% lectures/code %}}

``` r
set.seed(100)
runs <- replicate(1000, {
  s <- walking_world()
  sapply(sets, function(held) {
    coef(lm(reformulate(c("walk", held), "sbp"), s))[["walk"]]
  })
})
many <- cbind(average = rowMeans(runs),
              spread = apply(runs, 1, sd))
round(many, 2)
```

                     average spread
    Nothing            -8.03   0.45
    Age                -5.02   0.42
    Age, salt          -5.02   0.38
    Age, distance      -5.03   0.46
    Age, cuff          -4.26   0.41
    Age, weight        -2.02   0.38
    Age, extra visit   -2.30   0.39
    Everything          0.13   0.34

``` r
set.seed(11) # simulated: u is never recorded
n <- 1e6
u <- rnorm(n)
far <- rnorm(n)
join <- rbinom(n, 1, plogis(-u - 2 * far))
pressure <- 135 - 5 * join + 6 * u + rnorm(n, 0, 8)
amplify <- c(
  alone = coef(lm(pressure ~ join))[["join"]],
  with_distance = coef(lm(pressure ~ join + far))[["join"]])
round(amplify, 2)
```

            alone with_distance 
            -8.39         -9.97 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Weight and the visit came after joining. The cuff did not.

{{% lectures/code %}}

``` r
shown <- data.frame(res, set = factor(rownames(res),
                                      rev(rownames(res))))
right <- c("Age", "Age, salt", "Age, distance")
shown$verdict <- ifelse(shown$set %in% right,
                        "Passes the rule", "Fails it")
ggplot(shown, aes(estimate, set, colour = verdict,
                  shape = verdict)) +
  geom_vline(xintercept = truth, linetype = "dashed") +
  geom_vline(xintercept = 0, linewidth = 0.3) +
  geom_errorbar(aes(xmin = low, xmax = high), width = 0.3,
                orientation = "y") +
  geom_point(size = 3) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  scale_shape_manual(values = c(17, 16)) +
  labs(x = "Effect of joining on pressure (mm Hg)", y = NULL,
       colour = NULL, shape = NULL)
```

{{% lectures/then %}}
Chance or bias? The same world a thousand times
{{% /lectures/then %}}
{{% /lectures/code %}}

## The column that looks like a confounder

"Adjust only for what was there before the start," says a familiar rule, and the
cuff passes it. Owners joined less often than others
(41 against 52 in 100) and
ended with pressure 5.5 mm Hg higher. It is linked to both, so by the usual signs it is a confounder. Yet holding it
moves the estimate from 5.0 to 4.4.

Counting 400 people shows why, with worry and family history dealt out
independently.

{{% lectures/walkthrough id="2" %}}
Among cuff owners, who has a family history?
<!--slot-->

1.  100 are worried and have a family history. Either thing is a reason to buy a
    cuff, and this many own one.

    95

2.  Now take 100 with only the worry, and 100 with only the history. Their owners
    number

    50 and 50

3.  Of 100 with neither, the owners number

    5

4.  Among worried owners, work out the share with a family history.

    95 / 145 = 66%

5.  Do the same among unworried owners.

    50 / 55 = 91%

{{% lectures/result %}}

In all 400, half have a family history, worried or not. Among owners, the worried
have it less often: 66 against
91 in 100.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
cells <- expand.grid(worry = c(1, 0), family = c(1, 0))
cells$people <- 100
cells$owners <- cells$people *
  (0.05 + 0.45 * cells$worry + 0.45 * cells$family)
cells
```

      worry family people owners
    1     1      1    100     95
    2     0      1    100     50
    3     1      0    100     50
    4     0      0    100      5

``` r
own <- with(cells, tapply(owners, list(worry, family), sum))
history <- own[, "1"] / rowSums(own)
round(100 * history)
```

     0  1 
    91 66 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

An unworried owner needs another reason for the cuff, likely a parent with high
pressure. So among owners, those who join, mostly the less worried, more often
carry a family history, and have higher pressure for a reason unrelated to
walking. The group looks weaker than it is.

This is the **M trap**, after the shape of that back door. Here it costs
0.6 mm Hg, far less than ignoring age
did, and in other simple models too this kind of bias tends to be much smaller
than plain confounding.[^5]

## Good, bad and useless

{{% lectures/table %}}
<div class="table-scroll">

| Column      | What it is                  | Hold it?    |
|:------------|:----------------------------|:------------|
| Age         | causes both                 | Yes, needed |
| Salt        | causes pressure only        | Yes, helps  |
| Distance    | causes joining only         | No use      |
| Weight      | on the way                  | No          |
| Extra visit | result of both              | No          |
| Home cuff   | result of two hidden causes | No          |

</div>
<!--slot-->
What to do with each column, for the whole effect of joining.
{{% /lectures/table %}}

Full drawings are rare. A shorter rule[^6] asks of each column measured before the
start whether it is a cause of joining, or of the pressure. Hold it if either, unless it
is known to act only on who joins. Here that picks age and salt and
passes over the cuff, which causes nothing. Somebody still has to know
that.[^7]

## The other rows are not answers

The health officer's model gives a number for every column, and it is tempting to
read each as what that column does. We can check.

{{% lectures/table %}}
<div class="table-scroll">

| Column              | Its row says | Changing it does |
|:--------------------|-------------:|-----------------:|
| Joining the group   |         +0.1 |             -5.0 |
| Owning a cuff       |         +4.5 |              0.0 |
| Extra visit         |         +8.3 |              0.0 |
| Living 1 km further |         +0.1 |             +0.8 |

</div>
<!--slot-->
Practice world (simulated). Rows of the model with everything, and what changing each thing really does to pressure, in mm Hg.
{{% /lectures/table %}}

Buying a cuff does nothing here, yet its row says +4.5.
Living further from the park does raise pressure, by keeping people out of the
group, yet its row says next to nothing, because the group is held still.

Each row holds the *other* columns still, which seldom suits them all.
Reading them all as effects is the **table 2 fallacy**,
named after the second table of a medical paper, where such rows often
sit.[^8]

The same happens with real records. These are US adults examined between 2005 and
2010, whose deaths were followed to the end of 2019, and we use the
8,357 with blood pressure and every other answer we need. The model
is of high blood pressure and death, holding age, sex, smoking, body weight,
diabetes and family income.

{{% lectures/table %}}
<div class="table-scroll">

| Column          | Row in the pressure model |  Model built for it |
|:----------------|--------------------------:|--------------------:|
| Higher income   |       0.82 (0.79 to 0.85) | 0.78 (0.76 to 0.81) |
| Diabetes        |       1.53 (1.36 to 1.72) | 1.58 (1.41 to 1.78) |
| Current smoking |       2.50 (2.18 to 2.87) | 2.40 (2.09 to 2.75) |

</div>
<!--slot-->
Hazard ratios of death, with 95% intervals, in the same 8,357 US adults. 1 means no difference. Higher income: by one poverty line.
{{% /lectures/table %}}

A **hazard ratio** says how many times as fast deaths come in one group as in
another. In a drawing for income, smoking, weight, diabetes and pressure are steps
on the way from income to death. The pressure model holds them still, so its
income row leaves those routes out and lands nearer to 1. The gaps are modest,
and the two columns differ mainly in what each number means, which no printout
shows. Neither column proves an effect, because these people were assigned to
nothing.

{{% lectures/deeper %}}
The cohort models, and what to write
<!--slot-->

The drawing behind the last column has age and sex pointing at everything,
income at smoking, weight, diabetes and pressure, smoking at weight, diabetes
and pressure, weight at diabetes and pressure, diabetes at pressure, and all of
them at death. The adjustment set for each question is read from it: the causes,
direct or indirect, of the thing asked about. Draw smoking or diabetes
differently and the sets change.

All six models use the 8,357 people with every answer, so the
columns differ only in what was held. 861 people
with a missing answer are left out, which is itself a choice of who is in the
table. A hazard ratio averages over the whole follow-up and is not a risk ratio. The
models take each ratio to hold steady over the years;
[The Smokers Looked Fine](/lectures/community-epidemiology/confounding/) shows how to check
that, and finds it doubtful for age and smoking.

**To report**, give one effect from each model: the one it was built for. Name
every column held still and why. Say what was not measured (here schooling,
exercise, food and much else). If other coefficients must be shown, label them as
adjustment terms and not as effects. For two questions, fit two models.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
full <- lm(sbp ~ walk + age + salt + distance + cuff +
             weight + visit, d)
round(cbind(row = coef(full), confint(full)), 2)
```

                  row 2.5 % 97.5 %
    (Intercept) 28.72 24.78  32.66
    walk         0.11 -0.57   0.78
    age          0.51  0.48   0.54
    salt         2.26  2.12   2.41
    distance     0.10 -0.18   0.39
    cuff         4.54  3.96   5.11
    weight       0.63  0.60   0.67
    visit        8.31  7.62   9.00

``` r
library(survival)
cohort <- read.csv("../../data/cohort.csv")
cohort <- cohort[!is.na(cohort$sbp) & !is.na(cohort$dbp) &
                   !is.na(cohort$treated), ]
cohort$high <- with(cohort, sbp >= 140 | dbp >= 90 | treated == 1)
# dead within 9 years of the examination
cohort$dead <- cohort$died == 1 & cohort$months <= 108
cohort$smoking <- factor(cohort$smoking,
                         c("never", "former", "current"))
needed <- c("smoking", "bmi", "diabetes", "income")
same <- cohort[complete.cases(cohort[, needed]), ]
# hazard ratios with 95% limits
ratios <- function(right) {
  m <- coxph(reformulate(right, "Surv(months, died)"), same)
  cbind(ratio = exp(coef(m)), exp(confint(m)))
}
pressure <- ratios(c("high", "age", "sex", "smoking", "bmi",
                     "diabetes", "income"))
own_model <- rbind(
  income = ratios(c("income", "age", "sex"))["income", ],
  diabetes = ratios(c("diabetes", "age", "sex", "income",
                      "smoking", "bmi"))["diabetes", ],
  smoking = ratios(c("smoking", "age", "sex",
                     "income"))["smokingcurrent", ])
round(pressure, 2)
```

                   ratio 2.5 % 97.5 %
    highTRUE        1.28  1.14   1.44
    age             1.09  1.08   1.09
    sexmale         1.51  1.35   1.68
    smokingformer   1.39  1.23   1.58
    smokingcurrent  2.50  2.18   2.87
    bmi             1.00  0.99   1.01
    diabetes        1.53  1.36   1.72
    income          0.82  0.79   0.85

``` r
round(own_model, 2)
```

             ratio 2.5 % 97.5 %
    income    0.78  0.76   0.81
    diabetes  1.58  1.41   1.78
    smoking   2.40  2.09   2.75

{{% /lectures/code %}}

## No file draws the arrows

A real clinic's arrows come from knowing what happens first and what a body can
do, and the file cannot supply them.

The arrows left **out** are the strong claims, since each says "no effect at all".
If people far from the park were also poorer, we would need a new arrow. Data can
catch some wrong drawings but not all of them. And if something unrecorded drives
both joining and pressure, a back door stands open that no column can shut.
[What Would Change Our Mind?](/lectures/causal-inference/sensitivity/) works out
how large such a thing would have to be.

{{% lectures/deeper %}}
What the drawing forbids
<!--slot-->

Every missing arrow has consequences that data can contradict. If the drawing
d-separates two recorded things, they should be unrelated among people alike in
the columns held. The function above confirms four such claims, listed in the table
below.

Now ask the data. In each claim the slope of one on the other should be about
zero: for each year, kilometre or cuff, no change in the other thing.

{{% lectures/table %}}
<div class="table-scroll">

| Claimed unrelated     | Held         | Slope (95% interval)  |
|:----------------------|:-------------|:----------------------|
| Salt and age          | nothing      | 0.11 (-0.04 to 0.27)  |
| Cuff and age          | nothing      | 0.22 (-0.40 to 0.85)  |
| Distance and pressure | joining, age | -0.09 (-0.48 to 0.30) |
| Cuff and weight       | joining      | -0.13 (-0.63 to 0.37) |

</div>
<!--slot-->
Practice world (simulated). Four claims of the drawing.
{{% /lectures/table %}}

The data are compatible with all four. A drawing with no arrow from age to the
group would claim a slope of zero between them, and the data reject that clearly.
A slope near zero is not proof: small effects hide in wide intervals, and two
paths can cancel. And claims that all hold do not single out one drawing.

{{% lectures/code %}}

``` r
claims <- list(
  list("salt", "age", NULL),
  list("cuff", "age", NULL),
  list("distance", "sbp", c("walk", "age")),
  list("cuff", "weight", "walk"))
separated <- sapply(claims, function(k) {
  !any(sapply(all_paths(k[[1]], k[[2]]), is_open, held = k[[3]]))
})
separated
```

    [1] TRUE TRUE TRUE TRUE

``` r
slope <- function(k, data = d) {
  m <- lm(reformulate(c(k[[1]], k[[3]]), k[[2]]), data)
  round(c(slope = coef(m)[[k[[1]]]], confint(m)[k[[1]], ]), 3)
}
checks <- t(sapply(claims, slope))
rownames(checks) <- c("salt and age", "cuff and age",
  "distance and pressure", "cuff and weight")
checks
```

                           slope  2.5 % 97.5 %
    salt and age           0.113 -0.045  0.271
    cuff and age           0.224 -0.400  0.847
    distance and pressure -0.091 -0.484  0.301
    cuff and weight       -0.129 -0.626  0.367

``` r
# a drawing without the arrow from age to the group would claim
slope(list("age", "walk", NULL))
```

     slope  2.5 % 97.5 % 
    -0.011 -0.012 -0.009 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

So the health officer takes out weight, the visit and the cuff, which in the
practice world leaves a fall of 5.0 mm Hg. For real walkers we would first have to defend every arrow and every gap.
"Some of these gaps I do not believe yet," says the health officer, and keeps the
drawing to argue over.

[^1]: Greenland, S., Pearl, J., & Robins, J. M. (1999). Causal diagrams for
    epidemiologic research. *Epidemiology*, 10(1), 37-48.
    <https://doi.org/10.1097/00001648-199901000-00008>

[^2]: Hernán, M. A., & Robins, J. M. (2020). *Causal Inference: What If*.
    Chapman & Hall/CRC. Chapters 6 and 7. Free at
    <https://miguelhernan.org/whatifbook>

[^3]: Brookhart, M. A., Schneeweiss, S., Rothman, K. J., Glynn, R. J.,
    Avorn, J., & Stürmer, T. (2006). Variable selection for propensity score
    models. *American Journal of Epidemiology*, 163(12), 1149-1156.
    <https://doi.org/10.1093/aje/kwj149>

[^4]: Ding, P., & Miratrix, L. W. (2015). To adjust or not to adjust?
    Sensitivity analysis of M-bias and butterfly-bias. *Journal of Causal
    Inference*, 3(1), 41-57. <https://doi.org/10.1515/jci-2013-0021>

[^5]: Greenland, S. (2003). Quantifying biases in causal models:
    classical confounding vs collider-stratification bias. *Epidemiology*, 14(3),
    300-306. <https://doi.org/10.1097/01.EDE.0000042804.12056.6C>

[^6]: VanderWeele, T. J. (2019). Principles of confounder selection.
    *European Journal of Epidemiology*, 34(3), 211-219.
    <https://doi.org/10.1007/s10654-019-00494-6> The full rule also keeps
    stand-ins for unrecorded causes of both.

[^7]: For many more small drawings of good and bad controls: Cinelli, C.,
    Forney, A., & Pearl, J. (2022). A crash course in good and bad controls.
    *Sociological Methods & Research*, 53(3), 1071-1104.
    <https://doi.org/10.1177/00491241221099552>

[^8]: Westreich, D., & Greenland, S. (2013). The table 2 fallacy: presenting
    and interpreting confounder and modifier coefficients. *American Journal of
    Epidemiology*, 177(4), 292-298. <https://doi.org/10.1093/aje/kws412>
