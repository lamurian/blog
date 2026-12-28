---
title: Offered Is Not Taken
description: >-
  In a trial in Aceh, one child in five in the villages offered vitamin A never
  got a capsule. A lottery and one division say what the capsule did, if we can
  believe four things.
date: 2022-06-11T00:00:00.000Z
weight: 70
tags:
  - causal-inference
  - study-design
  - r
math: true
aliases:
  - /lectures/causal/instruments/
  - /lectures/causal/instruments/slide/
params:
  kind: lecture
---


"What if we have not measured everything?" asks the doctor. Finding twins,
weighting people, and
[letting a machine fit the model](/lectures/causal-inference/robust/) all make groups
alike in what somebody wrote down, and in nothing else.

"Then no sum on those columns can promise anything," says the statistician.
The health officer has an idea. "Borrow a lottery. I know a trial where
not everybody got what was drawn for them."

## A capsule, offered by lot

In Aceh, a province of Indonesia, 450 villages were divided by
chance in the 1980s.[^1] In 229 of
them, local volunteers were to give young children a large dose of vitamin A,
a capsule, and another six months later. The other
221 villages were followed for a year
without them.

A year later some of the children had died. The published counts are of real
children, in three groups.[^2] Behind each death is a family, and we ask
whether a capsule could have spared some of them.

{{% lectures/table id="tbl-counts" %}}

<div class="table-scroll">

| Group           | Children | Died | Per 1,000 |
|:----------------|---------:|-----:|----------:|
| Other villages  |   11,588 |   74 |       6.4 |
| Offered, got it |    9,675 |   12 |       1.2 |
| Offered, missed |    2,419 |   34 |      14.1 |

</div>

<!--slot-->
Table 1: Real counts from the trial in Aceh. Deaths within a year.
{{% /lectures/table %}}

Where capsules were offered, 80
children in 100 got one. One in five did not, and the counts do not say why.
Which children should we compare?

{{% lectures/code %}}

``` r
vitamin <- read.csv("../../data/vitamin-a.csv") # a real trial
vitamin
```

      offered received children deaths
    1       0        0    11588     74
    2       1        0     2419     34
    3       1        1     9675     12

{{% /lectures/code %}}

## Three comparisons give three answers

{{% lectures/walkthrough id="1" %}}
How many fewer deaths in 1,000, counted three ways?
<!--slot-->

1.  **By offer.** Every child in the other villages against every child in the
    offered ones, capsule or not. We subtract before rounding.

    6.4 − 3.8 =
    2.6

2.  **By receipt.** Whoever got no capsule, wherever they lived, against
    whoever got one.

    7.7 −
    1.2 = 6.5

3.  **Only those who did as planned.** The other villages against the offered
    children who got it. The missed are dropped.

    6.4 −
    1.2, which before rounding is
    5.1

{{% lectures/result %}}

The same children give 2.6,
6.5 or 5.1 fewer
deaths in 1,000.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{fewer} = 1000 \left( \frac{d_0}{n_0} - \frac{d_1}{n_1} \right)$$

\(d\) is the number who died and \(n\) the number of children, in the group
without (0) and with (1).

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
d <- vitamin$deaths
n <- vitamin$children
off <- vitamin$offered == 1
got <- vitamin$received == 1
per1000 <- function(rows) 1000 * sum(d[rows]) / sum(n[rows])
three <- rbind(
  by_offer     = c(per1000(!off), per1000(off)),
  by_receipt   = c(per1000(!got), per1000(got)),
  per_protocol = c(per1000(!off & !got), per1000(off & got)))
fewer <- three[, 1] - three[, 2]
round(cbind(three, fewer), 3)
```

                             fewer
    by_offer     6.386 3.804 2.582
    by_receipt   7.710 1.240 6.470
    per_protocol 6.386 1.240 5.146

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

These are called **intention to treat** (by offer), **as treated** (by
receipt) and **per protocol** (dropping those who strayed).

Look at the missed children before choosing. They died at
14.1 in 1,000, against
6.4 in villages where no capsule was handed out. Neither
group had a capsule. So unless the offer itself harmed them, the children it
missed were in more danger to begin with.

That spoils the last two sums. Those who got a capsule are what is left after
the children in more danger have dropped out, the table with a door of
[The Missing Rows](/lectures/causal-inference/selection/). The second sum even adds those
children to the comparison group. Both flatter the capsule.

Comparing by offer is safe. Chance chose the villages, so both sides should
hold the same mix of children. But it says what *offering* does when it reaches
four in five. The doctor wants to know what the capsule does in a child who
gets it.

## Two kinds of child in every village

Imagine that each child carries a hidden card, written before any lot was
drawn: "gets a capsule if it is offered", or "is missed even then". The first
are called **compliers**, the second **never takers**. The names are blunt: a
small child refuses nothing.

The lot cannot see the cards, so both sets of villages hold them in about the
same shares. We can read them in the offered villages, and work out what must
be in the others.

{{% lectures/walkthrough id="2" %}}
How did the compliers fare where nothing was offered?
<!--slot-->

1.  Offered villages had 2,419 never takers in
    12,094. Take the same share of the other
    11,588 children.

    0.200 × 11,588 =
    2,318

2.  Never takers get no capsule in either place, so give them the same death
    rate, 14.06 in 1,000.

    2,318 × 14.06 / 1,000 =
    32.6 deaths

3.  The other deaths belong to the compliers.

    74 − 32.6 =
    41.4 deaths

    41.4 / 9,270 × 1,000 =
    4.47

4.  Set them beside the compliers who did get a capsule.

    4.47 − 1.24 =
    3.23

{{% lectures/result %}}

Among children who get the capsule when offered, about
3.2 fewer in 1,000 died within the year.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$r_0 = \frac{r - (1 - c) \, r_n}{c}$$

\(r_0\) is the compliers' rate without a capsule, \(r\) the rate in the other
villages, \(r_n\) the never takers' rate, and \(c\) the share of compliers.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
share <- sum(n[off & got]) / sum(n[off]) # compliers
never_rate <- per1000(off & !got)
never_other <- (1 - share) * sum(n[!off])
never_dead <- never_other * never_rate / 1000
comp_other <- sum(n[!off]) - never_other
comp_dead <- sum(d[!off]) - never_dead
comp_rate <- 1000 * comp_dead / comp_other
c(share = share, never = never_other, never_dead = never_dead,
  compliers = comp_other, comp_dead = comp_dead,
  rate = comp_rate, fewer = comp_rate - per1000(off & got))
```

           share        never   never_dead    compliers    comp_dead         rate 
       0.7999835 2317.7916322   32.5774764 9270.2083678   41.4225236    4.4683487 
           fewer 
       3.2280386 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

So the fair partner for 1.2 is
4.5, and the third comparison used
6.4 (<a href="#fig-types" class="quarto-xref">Figure 1</a>).

<figure id="fig-types">
<img src="figures/fig-types-1.svg" alt="Two horizontal bars, each split into compliers, 80 in 100 children, and never takers, 20 in 100. Offered villages: compliers, who got a capsule, 1.2 deaths in 1,000; never takers 14.1. Other villages, shown faded because the split cannot be seen: compliers 4.5, never takers taken to be 14.1." loading="lazy">
<figcaption>Figure 1: Deaths in 1,000 children in a year, by kind of child. The faded row cannot be seen: it is worked out, not observed.</figcaption>
</figure>
{{% lectures/keynumber %}}
3.2
<!--slot-->

fewer deaths in 1,000 children in a year, among those who get the capsule when
their village is offered it. An estimate, with a margin that we come to
below.

{{% /lectures/keynumber %}}

There is a shortcut. If the offer changed nothing for the never takers, the
whole difference by offer came from the 80 in 100 whom it
moved:

2.58 / 0.800 =
3.23

A lot that moves people towards a treatment, and touches the outcome in no
other way, is called an **instrument**. The division is the **Wald estimate**.
It measures the **complier average causal effect**, in those whose treatment
the instrument changes.[^3] About the missed children it says nothing.

{{% lectures/takeaway %}}

Divide what the offer did by the share it moved. If the offer did nothing
else, that is the effect in those it moved, whatever nobody recorded.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
The argument in symbols, and where the counts come from
<!--slot-->

Write \(Z\) for the lot (1 offered), \(D\) for the capsule, and \(Y\) for death
within the year. \(D(1)\) and \(D(0)\) are what a child would get with and
without the offer: the two cards are the two values of \(D(1)\) when \(D(0)\)
is 0. **Defiers** would have \(D(0) = 1\) and <span class="lc-nowrap">\(D(1) = 0\),</span> and **always
takers** get the treatment either way.

The difference by offer adds up what the offer does to each kind, weighted by
its share. It does nothing to never takers or always takers, if it acts only
through <span class="lc-nowrap">\(D\).</span> With no defiers, what is left is

$$\text{ITT}_Y = \pi_c \, \tau_c$$

\(\text{ITT}_Y\) is the effect of the offer on <span class="lc-nowrap">\(Y\),</span> \(\pi_c\) the share of
compliers and \(\tau_c\) the effect of the capsule in them. The share is the
effect of the offer on <span class="lc-nowrap">\(D\):</span>

$$\pi_c = E[D \mid Z = 1] - E[D \mid Z = 0]$$

Dividing gives the Wald estimate, <span class="lc-nowrap">\(\tau_c = \text{ITT}_Y / \pi_c\).</span> This is the
result of Angrist, Imbens and Rubin. Those in the other villages got nothing,
so there are no always takers and no defiers, and compliers are the treated.

If the offer also changed the never takers' risk by <span class="lc-nowrap">\(\delta\),</span> then

$$\tau_c = \frac{\text{ITT}_Y - (1 - \pi_c) \, \delta}{\pi_c}$$

As a ratio rather than a difference, the compliers' risk with a capsule was
0.28 times their risk without, and the
risk by offer 0.60 times.

**The counts.** Ours are those of Sommer and Zeger (1991), as reprinted in a
worked example in Stan, which we compared them with.[^4] We did not check
them against the paper itself. The first report of the trial, in 1986, gave a
different set of children: those aged 12 to 71 months at the start, with
53 deaths in
10,919 in the offered villages and
75 in
10,231 in the others. Our counts are larger.
From the two summaries we read, we cannot say which children were added. A
correction to the 1991 paper appeared in 1994, which we have not seen.

{{% /lectures/deeper %}}

It was only a division. What did we have to believe to make it?

{{% lectures/code %}}

``` r
library(ggplot2)
brown <- "#8a4b00"
teal <- "#0f7981"
place <- c("Offered\nvillages", "Other\nvillages")
kind <- c("Compliers", "Never takers")
parts <- data.frame(
  place = factor(rep(place, each = 2), rev(place)),
  kind = factor(rep(kind, 2), rev(kind)),
  width = 100 * rep(c(share, 1 - share), 2),
  rate = c(per1000(off & got), never_rate, comp_rate, never_rate),
  seen = rep(c("seen", "worked out"), each = 2))
parts$mid <- ifelse(parts$kind == "Compliers",
                    50 * share, 100 - 50 * (1 - share))
ggplot(parts, aes(width, place)) +
  geom_col(aes(fill = kind, alpha = seen), colour = "white",
           width = 0.6) +
  geom_text(aes(x = mid, label = sprintf("%.1f", rate),
                colour = seen)) +
  annotate("text", x = c(0, 100), y = 2.55, hjust = c(0, 1),
           label = c("Compliers", "Never takers")) +
  scale_fill_manual(values = c(Compliers = teal,
    "Never takers" = brown)) +
  scale_alpha_manual(values = c(seen = 1, "worked out" = 0.3)) +
  scale_colour_manual(values = c(seen = "white",
    "worked out" = "black")) +
  scale_y_discrete(expand = expansion(add = c(0.5, 0.8))) +
  labs(x = "Share of the children (in 100)", y = NULL) +
  theme(legend.position = "none")
```

{{% /lectures/code %}}

## Four things we have to believe

Something unrecorded may decide both who is missed and who dies. In
<a href="#fig-arrows" class="quarto-xref">Figure 2</a> we need not know what, as long as the [arrows](/lectures/causal-inference/diagrams/)
are right.

<figure id="fig-arrows">
<img src="figures/fig-arrows-1.svg" alt="A diagram. An arrow runs from the lot to the capsule, and one from the capsule to death. A box of unrecorded causes has arrows to the capsule and to death, none to the lot. A dashed arrow from the lot straight to death is crossed out and marked no other road." loading="lazy">
<figcaption>Figure 2: The lot reaches death only by way of the capsule. The unrecorded causes may touch the capsule and death, but not the lot.</figcaption>
</figure>

**Chance chose the villages.** The lot had nothing to do with the children
living there. We rely on how it was done; these counts hold nothing from before
the start to check it with.

**The offer moved somebody.** By these counts a capsule reached
80 in 100 where offered and nobody elsewhere. This we can
check.

**The offer worked only through the capsule**, the **exclusion restriction**.
Volunteers came to the offered villages. If their visit did good by itself, we
have credited the capsule with it. The counts cannot settle this. To explain
the whole difference, visits alone would have had to prevent
2.6 deaths in 1,000.

**Nobody did the opposite**, or **monotonicity**: no child got a capsule
*because* their village was not offered one. It can seldom be checked, but here
nobody outside the offered villages got one.

A quieter one stands behind these: one child's capsule did nothing for another
child's risk. These counts cannot test that either.

The first is enough for the comparison by offer. The others are the price of
saying something about the capsule.[^5]

{{% lectures/code %}}

``` r
box <- data.frame(x = c(1, 5, 9, 7), y = c(1.6, 1.6, 1.6, 3.2),
  says = c("The lot", "Capsule", "Death", "Not recorded"))
way <- data.frame(x = c(2.1, 6.2, 6.3, 7.8),
  y = c(1.6, 1.6, 2.9, 2.9), xend = c(3.8, 8.1, 5.4, 8.8),
  yend = c(1.6, 1.6, 2, 2))
head <- arrow(length = unit(0.12, "inches"), type = "closed")
ggplot(box, aes(x, y)) +
  geom_segment(data = way, aes(xend = xend, yend = yend),
               arrow = head) +
  annotate("curve", x = 1.3, y = 1.25, xend = 8.7, yend = 1.25,
           curvature = 0.22, linetype = "dashed", arrow = head,
           colour = brown) +
  annotate("point", x = 5, y = 0.47, shape = 4, size = 5,
           stroke = 1.5, colour = brown) +
  annotate("text", x = 5, y = 0, label = "no other road",
           colour = brown) +
  geom_label(aes(label = says)) +
  coord_cartesian(xlim = c(0, 10), ylim = c(-0.2, 3.5)) +
  theme(axis.text = element_blank(), axis.title = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## How sure can we be?

If every child had been drawn separately, the estimate of
3.2 fewer deaths in 1,000 would have a 95% confidence
interval from about 1.0 to 5.5. By
offer it is 2.6, from about
0.8 to 4.4.

Both are **too narrow**. Villages were drawn, not children, about
53 to a village. Neighbours share water, harvest and
distance to a clinic, so they tell us less than as many strangers would, as in
any [cluster trial](/lectures/community-epidemiology/trial/). Our file has no villages, so
we cannot repair this. Had living together doubled the variance, the interval
would reach down to about zero. We do not know how much it did.

{{% lectures/deeper %}}
Two-stage least squares, and the right standard error
<!--slot-->

Software usually gets the Wald estimate by **two-stage least squares**. First
predict the capsule from the offer. Then regress death on that prediction.

The two agree. The standard error printed by the second regression is wrong. It
measures each child's leftover from the *predicted* capsule, a stand-in, when
the outcome belongs with the capsule that the child did or did not get:

$$\text{wrong:} \quad y_i - a - b \hat{D}_i$$

$$\text{right:} \quad y_i - a - b D_i$$

\(\hat{D}_i\) is the prediction for child <span class="lc-nowrap">\(i\),</span> and \(a\) and \(b\) are the
two coefficients.

Here wrong and right are almost equal, 1.154 and
1.153 in 1,000. The effect is tiny beside the scatter of
a rare death, so the two leftovers barely differ. That is luck, and a later box
shows a case where they do not. The robust error,
1.159, lets the scatter differ between children and
matches the one for the ratio used above. None of them knows about villages.

**Another interval.** For any proposed effect, take it off the children who got
a capsule, and ask whether offered and other villages now look alike. The
effects that pass form an **Anderson-Rubin interval**. It never divides by the
share, so it stays honest when the share is small.

It runs from 0.96 to 5.50 fewer in 1,000, much as
before. The usual measure of an instrument's strength, the first-stage \(F\)
statistic, is 46,343.

With \(m\) children in a village and an intracluster correlation \(\rho\) (how
alike neighbours are), the variance grows by about <span class="lc-nowrap">\(1 + (m - 1)\rho\).</span> With
53 children, a doubling needs a \(\rho\) near
0.02. Villages of unequal size would need less.

**For a report:** "Among 23,682 children in 450 villages
randomised to be offered vitamin A or not, deaths within a year were
3.8 per 1,000 where offered and
6.4 elsewhere (intention to treat). 80% of those offered received it. The
complier average causal effect, with randomisation as instrument, was
3.2 fewer deaths per 1,000 (95% confidence interval
1.0 to 5.5). This interval ignores
clustering by village and is too narrow."

{{% lectures/code %}}

``` r
first <- lm(received ~ offered, kids)
kids$predicted <- fitted(first)
second <- lm(died ~ predicted, kids)
round(c(two_stage = 1000 * coef(second)[[2]],
        wald = 1000 * wald), 4)
```

    two_stage      wald 
       -3.228    -3.228 

``` r
a <- coef(second)[[1]]
b <- coef(second)[[2]]
X <- cbind(1, kids$predicted)
bread <- solve(crossprod(X))
se_b <- function(left) {
  sqrt(bread[2, 2] * sum(left^2) / (nrow(kids) - 2))
}
right <- kids$died - a - b * kids$received
robust <- bread %*% crossprod(X * right) %*% bread
errors <- 1000 * c(
  wrong = se_b(kids$died - a - b * kids$predicted),
  right = se_b(right), robust = sqrt(robust[2, 2]),
  ratio = se_wald)
round(errors, 4)
```

     wrong  right robust  ratio 
    1.1536 1.1529 1.1592 1.1592 

``` r
gap <- function(effect) {
  z <- kids$died - effect * kids$received
  (mean(z[on]) - mean(z[!on])) / se_diff(z)
}
ar <- 1000 * c(
  uniroot(function(e) gap(e) - 1.96, c(-0.02, wald),
          tol = 1e-9)$root,
  uniroot(function(e) gap(e) + 1.96, c(wald, 0.01),
          tol = 1e-9)$root)
round(ar, 2)
```

    [1] -5.50 -0.96

``` r
# strength of the push, and the clustering that would undo it
strength <- summary(first)$fstatistic[[1]]
c(F = strength,
  inflation = (wald / (1.96 * se_wald))^2,
  per_village = sum(n) / 450)
```

              F   inflation per_village 
    46343.29546     2.01855    52.62667 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

A trial hands us a strong lot. What if the push is gentle?

{{% lectures/code %}}

``` r
kids <- vitamin[rep(1:3, n), c("offered", "received")]
kids$died <- unlist(Map(function(x, m) rep(1:0, c(x, m - x)),
                        d, n))
on <- kids$offered == 1
# standard error of a difference between offered and others
se_diff <- function(z) {
  sqrt(var(z[on]) / sum(on) + var(z[!on]) / sum(!on))
}
wald <- (mean(kids$died[on]) - mean(kids$died[!on])) / share
se_wald <- se_diff(kids$died - wald * kids$received) / share
ci <- function(est, se) est + c(-1.96, 1.96) * se
offer_ci <- ci(share * wald, se_diff(kids$died))
wald_ci <- ci(wald, se_wald)
round(1000 * rbind(offer = offer_ci, wald = wald_ci), 2)
```

          [,1]  [,2]
    offer -4.4 -0.76
    wald  -5.5 -0.96

{{% lectures/then %}}
Two-stage least squares, and the right standard error
{{% /lectures/then %}}
{{% /lectures/code %}}

## A gentle push gives wild answers

"So at our clinic," says the doctor, "I send a reminder letter to half the
patients, drawn by lot." Before trying, we **simulate**: we invent the
patients, so that we know the truth. The medicine lowers blood pressure by
exactly 10 mm Hg. Something that nobody records makes a patient likelier to
take it and also raises their pressure. Each study has 1,000 patients, and the
letter makes 40, 12 or only 4 in 100 take the medicine who would not have.

It is like weighing an envelope on bathroom scales, by stepping on with and
without it: the wobble swamps the difference. Dividing by a share of 4 in 100
multiplies the difference by 25, wobble and all.

<figure id="fig-weak">
<img src="figures/fig-weak-1.svg" alt="Two panels, three rows each, for letters that move 40, 12 and 4 patients in 100. When the letter acts only through the medicine, the middle estimates are -10, -10 and -8 against a truth of minus 10, and the bars grow from narrow to wider than the whole plot. When the letter also lowers pressure by 2 mm Hg, the middle estimates move to -15, -27 and -53." loading="lazy">
<figcaption>Figure 3: Simulated patients, 2,000 studies a row. Dot: the middle study. Thick bar: half the studies. Thin bar: 95 in 100, running past the edge where cut. The dashed line is the truth.</figcaption>
</figure>

Simply comparing takers with the rest gives −2.1 mm Hg even with
the firm push. The lot does far better: 95 studies in 100 land
between −14 and −7 (<a href="#fig-weak" class="quarto-xref">Figure 3</a>). With 4
in 100 moved they land between −150 and
89, and 30 in 100 say that the
medicine *raises* pressure. This is a **weak instrument**. Its middle study,
−8, also creeps towards the answer that the lot was meant
to escape. A rough rule of thumb asks a score of the push's strength to pass
10.[^6]

{{% lectures/code %}}

``` r
# invented patients; the medicine lowers pressure by 10 mm Hg
study <- function(share, leak = 0, ill_bp = 8, n = 1000) {
  letter <- rep(0:1, n / 2)   # drawn by lot
  ill <- rnorm(n)             # never recorded
  cut <- sqrt(2) * qnorm(0.7) # 30 in 100 take it anyway
  push <- cut - sqrt(2) * qnorm(0.7 - share)
  takes <- as.numeric(ill + rnorm(n) + push * letter > cut)
  bp <- 150 + ill_bp * ill - 10 * takes - leak * letter +
    rnorm(n, sd = 8)
  on <- letter == 1
  apart <- function(z) mean(z[on]) - mean(z[!on])
  spread <- function(z) {
    sqrt(var(z[on]) / sum(on) + var(z[!on]) / sum(!on))
  }
  est <- apart(bp) / apart(takes)
  predicted <- ifelse(on, mean(takes[on]), mean(takes[!on]))
  sx <- sum((predicted - mean(predicted))^2)
  se <- function(used) {
    left <- bp - mean(bp) - est * (used - mean(takes))
    sqrt(sum(left^2) / (n - 2) / sx)
  }
  c(estimate = est, right = se(takes), wrong = se(predicted),
    f = (apart(takes) / spread(takes))^2,
    ar_holds = abs(apart(bp + 10 * takes)) <
      1.96 * spread(bp + 10 * takes),
    takers = mean(bp[takes == 1]) - mean(bp[takes == 0]))
}
shares <- c(0.40, 0.12, 0.04)
run <- function(share, leak) {
  set.seed(70)
  replicate(2000, study(share, leak))
}
clean <- lapply(shares, run, leak = 0)
leaky <- lapply(shares, run, leak = 2)
middle <- function(runs) {
  quantile(runs["estimate", ], c(0.025, 0.25, 0.5, 0.75, 0.975))
}
q_clean <- sapply(clean, middle)
q_leaky <- sapply(leaky, middle)
colnames(q_clean) <- colnames(q_leaky) <- shares
round(q_clean, 1)
```

            0.4  0.12   0.04
    2.5%  -13.9 -27.1 -150.2
    25%   -11.3 -14.6  -22.2
    50%   -10.0 -10.1   -8.2
    75%    -8.9  -6.5    2.7
    97.5%  -6.7   0.3   88.6

``` r
round(q_leaky, 1)
```

            0.4  0.12   0.04
    2.5%  -19.3 -57.6 -641.5
    25%   -16.4 -33.9  -93.2
    50%   -15.1 -27.1  -52.6
    75%   -13.8 -21.9  -33.0
    97.5% -11.4 -13.8  355.0

``` r
road <- c("Letter acts through the medicine only",
          "Letter also lowers pressure by 2")
rows <- c("40 in 100", "12 in 100", "4 in 100")
q <- cbind(q_clean, q_leaky)
sim <- data.frame(
  road = factor(rep(road, each = 3), road),
  moved = factor(rep(rows, 2), rev(rows)),
  low = q[1, ], q1 = q[2, ], mid = q[3, ], q3 = q[4, ],
  high = q[5, ])
ggplot(sim, aes(mid, moved)) +
  geom_vline(xintercept = -10, linetype = "dashed") +
  geom_segment(aes(x = low, xend = high, yend = moved),
               colour = teal) +
  geom_segment(aes(x = q1, xend = q3, yend = moved),
               colour = teal, linewidth = 2.4) +
  geom_point(size = 3) +
  facet_wrap(~road, ncol = 1) +
  coord_cartesian(xlim = c(-80, 40)) +
  scale_x_continuous(breaks = c(-70, -40, -10, 20)) +
  labs(x = "Estimated change in pressure (mm Hg)",
       y = "Letter moves")
```

{{% /lectures/code %}}

## When the letter does something else

Now suppose the letter also advises less salt, and that this alone lowers
pressure by 2 mm Hg: a second road from the lot to the outcome.

{{% lectures/walkthrough id="3" %}}
How far does a leak of 2 mm Hg move the answer?
<!--slot-->

1.  The letter moves 40 in 100. Compared with the others, its group's pressure
    falls by 0.40 × 10 from the medicine and 2 from the salt:
    6.0 mm Hg.

    6.0 / 0.40 =
    15

2.  It moves 12 in 100.

    3.2 / 0.12 =
    27

3.  It moves 4 in 100.

    2.4 / 0.04 =
    60

{{% lectures/result %}}

The answers claim falls of 15,
27 and
60 mm Hg, where the medicine gives 10.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$\text{answer} = \tau + \frac{\delta}{s}$$

\(\tau\) is the true effect, \(\delta\) what the offer does by itself and \(s\)
the share it moves.

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
moved <- c(0.40, 0.12, 0.04)
by_offer_bp <- -10 * moved - 2 # medicine, then the leak
rbind(moved, by_offer_bp, answer = by_offer_bp / moved)
```

                 [,1]      [,2]   [,3]
    moved         0.4   0.12000   0.04
    by_offer_bp  -6.0  -3.20000  -2.40
    answer      -15.0 -26.66667 -60.00

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The lower panel of the figure agrees, roughly so for the weakest push. A bigger
study only gives the wrong answer more firmly.

{{% lectures/takeaway %}}

The smaller the share that the offer moves, the more the division magnifies
chance, and anything else that the offer does.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
Checking a weak or leaky instrument
<!--slot-->

For each run we take the typical \(F\) and the two standard errors, and count
how often an Anderson-Rubin interval holds the true effect.

The typical \(F\) is 188, 15 and
1.7. Anderson-Rubin intervals hold the truth about
95 times in 100 with each of the three pushes, as
promised. The price is width: in 73 in 100 of the weakest
studies the interval runs off without limit on both sides. That is an honest
way to say that the data cannot tell.

They give no protection against the leak. With it they hold the truth only
18 times in 100.

The wrong standard error from the second regression was too small here
(1.67 against
1.80 with the firm push). With the unrecorded
cause acting the other way, it is too large:
2.17 against 1.79. It
can err in either direction.

**What to check.** Report how much the instrument moves treatment, with <span class="lc-nowrap">\(F\).</span>
Report the effect by offer, which needs only the lot. Say why the offer could
act in no other way, and how large a leak would overturn the answer.

{{% lectures/code %}}

``` r
look <- function(runs) {
  c(F = median(runs["f", ]),
    spread_right = median(runs["right", ], na.rm = TRUE),
    spread_wrong = median(runs["wrong", ], na.rm = TRUE),
    ar_holds = 100 * mean(runs["ar_holds", ]))
}
checks <- sapply(clean, look)
colnames(checks) <- shares
round(checks, 1)
```

                   0.4 0.12 0.04
    F            187.9 15.4  1.7
    spread_right   1.8  6.1 21.0
    spread_wrong   1.7  5.6 16.9
    ar_holds      94.6 94.6 94.6

``` r
round(sapply(leaky, look)["ar_holds", ], 1)
```

    [1] 17.6 17.6 17.6

``` r
# share of studies where the F statistic is below 3.84
flat <- mean(clean[[3]]["f", ] < 3.84)
flat
```

    [1] 0.732

``` r
# the same wrong standard error, the unrecorded cause reversed
set.seed(71)
turned <- replicate(2000, study(0.40, ill_bp = -8))
round(apply(turned[c("right", "wrong"), ], 1, median), 2)
```

    right wrong 
     1.79  2.17 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Is there a lottery that needs no letters?

## A lot drawn at conception

Each of us got one of each parent's two copies of most genes by something close
to a draw, before any habit began. Suppose one version of a gene raises a
substance in the blood a little. Compare those who carry it with those who do
not, and divide by how much it raises the substance. This Wald estimate is
called **Mendelian randomisation**.[^7]

It has its own doubts. A gene may act on other things too, called
**pleiotropy**: the letter about salt. Each gene is a weak push. A gene travels
with its neighbours, and people of different ancestry differ in genes and in
lives. A small difference over a whole life is not a tablet started at sixty.

Here is a **simulation** with 50,000 invented people and eight invented gene
variants. The substance does nothing to a certain harm, but an unrecorded cause
raises both, and three variants touch the harm directly.

<figure id="fig-genes">
<img src="figures/fig-genes-1.svg" alt="Eight estimates with intervals. Variants 1 to 5 lie near zero. Variants 6 to 8, the ones that touch the harm directly, lie near 0.4. A solid line for the plain association stands far to the right, at 0.49." loading="lazy">
<figcaption>Figure 4: Simulated. Each row asks one invented gene what the substance does. The truth is nothing, the dashed line. Simply relating the two gives the solid line.</figcaption>
</figure>

In <a href="#fig-genes" class="quarto-xref">Figure 4</a> the genes disagree, and that is the warning. We know which three
leak only because we made them.

{{% lectures/deeper %}}
Putting genes together, and what to report
<!--slot-->

Average the ratios, giving precise ones more weight
(<span class="lc-nowrap">\(w_j = 1 / \text{se}_j^2\),</span> for variant \(j\) with ratio <span class="lc-nowrap">\(r_j\)):</span>

$$\hat{\tau} = \frac{\sum w_j r_j}{\sum w_j}$$

All eight together give 0.17, an effect that
does not exist, and the five clean ones 0.02.
The middle value of the eight ratios, 0.10, is
disturbed less, since three strays cannot drag it far, but it is still pulled
their way. It helps only while the leaky genes are few, and nothing in the data
proves that they are.

Real studies often take the two slopes from two different sets of people. A
reporting guideline, STROBE-MR, asks authors to say why the method fits the
question, how the variants were chosen and how the assumptions were examined.[^8]

{{% lectures/code %}}

``` r
pooled <- function(k) {
  weighted.mean(genes$ratio[k], 1 / genes$se[k]^2)
}
together <- c(all_eight = pooled(1:8), clean_five = pooled(1:5),
              median = median(genes$ratio))
round(together, 3)
```

     all_eight clean_five     median 
         0.166      0.017      0.095 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(70) # invented people and invented genes
m <- 50000
G <- matrix(rbinom(m * 8, 2, 0.3), m, 8) # 0, 1 or 2 copies
hidden <- rnorm(m)
substance <- drop(G %*% rep(0.15, 8)) + hidden + rnorm(m)
direct <- c(0, 0, 0, 0, 0, 0.06, 0.05, 0.07) # three leak
harm <- drop(G %*% direct) + hidden + rnorm(m) # none from it
one_gene <- function(j) {
  up <- coef(lm(substance ~ G[, j]))[[2]]
  out <- coef(summary(lm(harm ~ G[, j])))[2, 1:2]
  c(ratio = out[[1]] / up, se = out[[2]] / up)
}
genes <- as.data.frame(t(sapply(1:8, one_gene)))
crude <- coef(lm(harm ~ substance))[[2]]
round(genes, 3)
```

       ratio    se
    1 -0.060 0.071
    2  0.030 0.069
    3  0.079 0.063
    4 -0.084 0.065
    5  0.111 0.066
    6  0.364 0.059
    7  0.420 0.059
    8  0.352 0.067

``` r
crude
```

    [1] 0.4860933

``` r
genes$gene <- factor(paste("Variant", 1:8),
                     rev(paste("Variant", 1:8)))
genes$kind <- ifelse(direct > 0, "leaks", "clean")
ggplot(genes, aes(ratio, gene, colour = kind, shape = kind)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = crude) +
  geom_segment(aes(x = ratio - 1.96 * se,
                   xend = ratio + 1.96 * se, yend = gene)) +
  geom_point(size = 3) +
  scale_colour_manual(values = c(clean = teal, leaks = brown)) +
  scale_shape_manual(values = c(16, 17)) +
  labs(x = "Estimated effect of the substance", y = NULL) +
  theme(legend.position = "none")
```

{{% lectures/then %}}
Putting genes together, and what to report
{{% /lectures/then %}}
{{% /lectures/code %}}

## What we tell the director

> In a trial in Aceh, villages were drawn by lot to be offered vitamin A. In
> those villages 2.6 fewer children in 1,000 died
> in a year. Among children who got the capsule when offered, we estimate
> 3.2 fewer, if the offer helped in no other way. The
> margin is wider than our file can show. We cannot say what the capsule would
> have done for the children who were missed.

This is one old trial in one place, and no guide to what any child should be
given today. For the clinic: a programme is judged by what offering does, while
a patient wants to hear what taking does, and may not be a complier.

"Our medicines were never drawn by lot," says the director. "Then we look for a
lot that is already there," says the health officer. A lottery drew the
villages. Sometimes a birthday does it. Can a birthday be an experiment? That is
the question of [The Sixty-Fifth Birthday](/lectures/causal-inference/threshold/).

[^1]: Sommer, A., Tarwotjo, I., Djunaedi, E., West, K. P., Loeden, A. A.,
    Tilden, R., & Mele, L. (1986). Impact of vitamin A supplementation on
    childhood mortality: a randomised controlled community trial. *The Lancet*,
    327(8491), 1169-1173. <https://doi.org/10.1016/S0140-6736(86)91157-8>

[^2]: Sommer, A., & Zeger, S. L. (1991). On estimating efficacy from
    clinical trials. *Statistics in Medicine*, 10(1), 45-52.
    <https://doi.org/10.1002/sim.4780100110>

[^3]: Angrist, J. D., Imbens, G. W., & Rubin, D. B. (1996). Identification of
    causal effects using instrumental variables. *Journal of the American
    Statistical Association*, 91(434), 444-455.
    <https://doi.org/10.1080/01621459.1996.10476902>

[^4]: Lee, J., Feller, A., & Rabe-Hesketh, S. (2023). Instrumental variables
    analysis of randomized experiments with one-sided noncompliance.
    <https://mc-stan.org/learn-stan/case-studies/cace_one-sided.html>

[^5]: On how much these conditions ask: Hernán, M. A., & Robins, J. M. (2006).
    Instruments for causal inference: an epidemiologist's dream?
    *Epidemiology*, 17(4), 360-372.
    <https://doi.org/10.1097/01.ede.0000222409.00878.37>

[^6]: Huntington-Klein, N. *The Effect*, chapter 19, on instrumental
    variables. <https://theeffectbook.net/ch-InstrumentalVariables.html>

[^7]: Davey Smith, G., & Hemani, G. (2014). Mendelian randomization: genetic
    anchors for causal inference in epidemiological studies. *Human Molecular
    Genetics*, 23(R1), R89-R98. <https://doi.org/10.1093/hmg/ddu328>

[^8]: Skrivankova, V. W., Richmond, R. C., Woolf, B. A. R., et al. (2021).
    Strengthening the reporting of observational studies in epidemiology using
    Mendelian randomization: the STROBE-MR statement. *JAMA*, 326(16),
    1614-1621. <https://doi.org/10.1001/jama.2021.18236>
