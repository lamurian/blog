---
title: Two Questions, One Trial
description: >-
  The doctor has two drugs and money for one trial. A lottery, a second lottery,
  and some care about who is compared with whom can do the work of thousands of
  extra patients.
date: 2020-12-19T00:00:00.000Z
weight: 80
tags:
  - study-design
  - hypothesis
  - r
math: true
params:
  kind: lecture
---


The doctor has two drugs in mind for the same patients, and in the budget there
is money for one trial. "So which question do I drop?"

"Why drop one?" says the statistician.

"Two drugs, two questions, two trials."

"One trial, perhaps. A clever plan can do the work of a great many patients."

"Can it replace a thousand of them?" says the doctor, who does not believe it.

The doctor's two drugs belong to our story. To answer, we borrow two real trials
and invent one, and we will say which is which.

## Two ways to waste patients

The doctor's first idea is generous: give both drugs to everybody, and see
whether fewer die than last year. If fewer do, which drug did it? Perhaps one,
perhaps both, or perhaps neither, because this year's patients are
[not last year's](/lectures/biostatistics/hypothesis/).

The second idea is tidier: two trials, each with half the patients. Each is
fair, and each is small. In [Two Honest
Teams](/lectures/statistics/variation/), four times the people gave half the
scatter. Run that backwards, and half the people give about 1.4 times the
scatter. Both answers come out blurred.

Anything cleverer is built on the lottery. What is it for?

## The lottery can be drawn again

"Fair groups," says the doctor. True, and
[worth a great deal](/lectures/biostatistics/hypothesis/). The coin buys a
second thing: it tells us exactly what else could have happened.

Take a real trial from Ghana, met in
[Randomise the Village](/lectures/community-epidemiology/trial/). Chance split
32 health centres into two equal groups. One gave patients
with high blood pressure health insurance and regular checks. The other added
nurses trained to treat. For each centre we take one number: how far its
patients' systolic (upper) blood pressure fell in a year, on average.

The pressure fell 2.9 mm Hg more in the nurse centres. Luck of the
draw? Suppose the training made no difference to any centre. Then each would
have shown the same fall in either group, and all that chance decided was which
centres got the label "nurses". We can draw those lots again. Try it on six
centres first, as if they were the whole trial.

{{% lectures/walkthrough id="1" %}}
Could the lots alone give this gap between six centres?
<!--slot-->

1.  Take the first three centres of each group, and average their falls in
    mm Hg.

    insurance: 16.9, 18.5, 6.8; average
    14.1

    nurses: 13.4, 17.4, 19.9; average
    16.9

2.  Subtract.

    16.9 − 14.1 =
    2.8

3.  Any three of the six could have been "nurses": 20 lotteries.
    Their gaps go up or down, with these sizes.

    0.8, 1.6, 1.9, 2.5, 2.8, 3.6, 4.2, 5.2, 5.9, 6.2

4.  Count the lotteries with a gap of 2.8 or more.

    12 of 20

{{% lectures/result %}}

A gap like ours turns up in 12 of the 20 lotteries
(p = 0.6). Six centres cannot tell it from luck.
Even the largest possible gap would turn up in
2 of 20.

{{% /lectures/result %}}
{{% lectures/formula %}}

$$p = \frac{\text{lotteries at least as extreme}}{\text{all lotteries}}$$

{{% /lectures/formula %}}
{{% lectures/code %}}

``` r
six <- centre[c(which(!nurse)[1:3], which(nurse)[1:3]), ]
six[, c("centre", "arm", "fall")]
```

       centre       arm     fall
    1       1 insurance 16.94211
    2       2 insurance 18.54000
    3       3 insurance  6.80000
    17     17    nurses 13.41200
    18     18    nurses 17.35909
    19     19    nurses 19.92500

``` r
lots <- combn(6, 3) # every way to name three "nurses"
gaps <- apply(lots, 2, function(i) {
  mean(six$fall[i]) - mean(six$fall[-i])
})
round(sort(gaps), 1)
```

     [1] -6.2 -5.9 -5.2 -4.2 -3.6 -2.8 -2.5 -1.9 -1.6 -0.8  0.8  1.6  1.9  2.5  2.8
    [16]  3.6  4.2  5.2  5.9  6.2

``` r
real <- mean(six$fall[4:6]) - mean(six$fall[1:3])
extreme <- sum(abs(gaps) >= abs(real) - 1e-9)
c(real = real, extreme = extreme, lots = ncol(lots))
```

         real   extreme      lots 
     2.804662 12.000000 20.000000 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

For all the centres there are 601 million lotteries,
so we let the computer draw 5,000 of them at random.

<figure id="fig-shuffle">
<img src="figures/fig-shuffle-1.svg" alt="Histogram of 5,000 gaps between the group averages, a bell around zero reaching from about -7 to 6 mm Hg. Two vertical lines stand at minus and plus 2.9. The bars outside them are shaded differently." loading="lazy">
<figcaption>Figure 1: 5,000 new lotteries for the 32 real centres in Ghana, each as if the care made no difference. The lines mark the gap that the trial found, up and down.</figcaption>
</figure>

If the care had made no difference to any centre, a gap of 2.9 mm
Hg or more, either way, would come up in about 14 lotteries
in 100 (p = 0.14). That is not rare. It does not show that the
nurses did nothing; these centres cannot settle it.

The pile in <a href="#fig-shuffle" class="quarto-xref">Figure 1</a> is called a **randomisation distribution**, and
reading a p-value off it is a **randomisation test**. It needs no bell curve and
no town from which the centres were drawn.

{{% lectures/takeaway %}}

A real lottery supplies its own test, if you redraw the lots the way they were
drawn.

{{% /lectures/takeaway %}}

That matters here. The Ghana team paired
centres by town or countryside and drew within each pair.[^1] The public
file does not say who was paired with whom, so our free shuffle only
approximates their lottery.

{{% lectures/deeper %}}
The chance in the lottery, with its variance
<!--slot-->

Two piles look alike and answer different questions. The **sampling
distribution** draws new people from a population and speaks about that
population. The **randomisation distribution** keeps the people and draws new
allocations. It speaks about these centres, under a stated supposition: that
each one's result would have been the same in either group (the **sharp null
hypothesis**, "no effect on anybody", which is more than "no effect on
average").

**The variance, exactly.** Let the \(N\) fixed results have variance \(S^2\)
(divisor <span class="lc-nowrap">\(N - 1\)),</span> and let a lottery pick \(n_1\) of them for group 1 and
leave <span class="lc-nowrap">\(n_0\).</span> Group 1 is then a sample without replacement, so its average has
variance <span class="lc-nowrap">\((S^2 / n_1)(n_0 / N)\):</span> the finite population correction of
[Two Honest Teams](/lectures/statistics/variation/). The total \(T\) is fixed,
so the gap is

$$d = \bar{y}_1 - \frac{T - n_1 \bar{y}_1}{n_0}
  = \frac{N}{n_0} \bar{y}_1 - \frac{T}{n_0}$$

and therefore

$$\operatorname{Var}(d) = \frac{N^2}{n_0^2} \cdot \frac{S^2 n_0}{n_1 N}
  = S^2 \left( \frac{1}{n_1} + \frac{1}{n_0} \right)$$

If the care does have an effect, each centre has two possible results, one for
each group. Neyman's formula for the variance of the gap over the lotteries is
\(S_1^2 / n_1 + S_0^2 / n_0 - S_\tau^2 / N\), where \(S_\tau^2\) is the
variance of the centres' own effects. The last term can never be estimated,
since no centre is seen in both groups. Leaving it out errs on the safe side.

**Restricted lotteries.** The test must permute as the design did. As a check,
we can shuffle only among town centres and only among countryside centres, as
the file marks them. This is not the authors' pairing, which we cannot rebuild,
and [the file's marks disagree with the paper](/lectures/community-epidemiology/trial/).

Here the three agree closely. With 5,000 drawn lotteries the p-value itself
wobbles by about 0.005, and adding one to the count and to the number drawn
keeps the test honest when few lotteries are as extreme. For a table of two by
two, running through every lottery gives
[Fisher's exact test](/lectures/biostatistics/independence/).

[Asking a Fair Question](/lectures/biostatistics/hypothesis/) dealt labels
again for patients who had never been near a coin, and had to suppose that they
could be swapped. After a real lottery nobody has to suppose it.

{{% lectures/code %}}

``` r
# six centres: all 20 lotteries. 32 centres: 5,000 of them
c(all_lotteries = mean(gaps^2),
  formula = var(six$fall) * (1 / 3 + 1 / 3))
```

    all_lotteries       formula 
         15.25437      15.25437 

``` r
c(drawn = sd(again),
  formula = sqrt(var(centre$fall) * (1 / 16 + 1 / 16)))
```

       drawn  formula 
    1.932459 1.936403 

``` r
urban <- ghana$urban[match(centre$centre, ghana$centre)]
set.seed(2)
within <- replicate(5000, {
  label <- nurse
  for (u in 0:1) {
    label[urban == u] <- sample(nurse[urban == u])
  }
  mean(centre$fall[label]) - mean(centre$fall[!label])
})
c(free = p_ghana, within_town = mean(abs(within) >= abs(gap)),
  welch = t.test(fall ~ arm, data = centre)$p.value)
```

           free within_town       welch 
      0.1448000   0.1316000   0.1425001 

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
ghana <- read.csv("../../data/ghana.csv") # a real trial
ghana$fall <- ghana$sbp_0 - ghana$sbp_12
done <- ghana[!is.na(ghana$fall), ] # both readings there
centre <- aggregate(fall ~ centre + arm, data = done, FUN = mean)
centre <- centre[order(centre$centre), ]
nurse <- centre$arm == "nurses"
gap <- mean(centre$fall[nurse]) - mean(centre$fall[!nurse])
c(nurses = mean(centre$fall[nurse]),
  insurance = mean(centre$fall[!nurse]), gap = gap)
```

       nurses insurance       gap 
    19.524436 16.656181  2.868255 

{{% lectures/then %}}
Could the lots alone give this gap between six centres?
{{% /lectures/then %}}

``` r
set.seed(1)
again <- replicate(5000, {
  label <- sample(nurse) # the same 16 and 16, drawn again
  mean(centre$fall[label]) - mean(centre$fall[!label])
})
mean(abs(again) >= abs(gap))
```

    [1] 0.1448

``` r
drawn <- data.frame(gap = again,
  where = ifelse(abs(again) >= gap, "as far", "nearer"))
ggplot(drawn, aes(gap, fill = where)) +
  # bin edges fall on both lines
  geom_histogram(binwidth = gap / 7, boundary = gap) +
  geom_vline(xintercept = c(-gap, gap), linewidth = 0.8) +
  scale_fill_manual(values = c("as far" = "#8a4b00",
                               nearer = "#b4b7ba"),
                    guide = "none") +
  labs(x = "Gap between the groups (mm Hg)", y = "Lotteries")
```

{{% lectures/then %}}
The chance in the lottery, with its variance
{{% /lectures/then %}}
{{% /lectures/code %}}

## Two questions, one trial

Back to the doctor's two drugs. Toss one coin for the first drug, and a
separate coin for the second. Every patient lands in one of four groups: both
drugs, one, the other, or neither. Such a trial is **factorial**.

Researchers did exactly this in the 1980s. **ISIS-2** was a real trial in
17,187 patients with a suspected heart attack. It tested an
infusion of streptokinase, which dissolves clots, and aspirin tablets, each
against a dummy (a placebo), and counted deaths from heart and blood vessel
causes within five weeks.[^2] <a href="#fig-factorial" class="quarto-xref">Figure 2</a> shows the trick.

<figure id="fig-factorial">
<img src="figures/fig-factorial-1.svg" alt="Two grids of two by two boxes holding 4,300, 4,300, 4,295 and 4,292 patients. In the first grid, headed Streptokinase, the two boxes of the streptokinase row are shaded. In the second, headed Aspirin, the two boxes of the aspirin column are shaded." loading="lazy">
<figcaption>Figure 2: The same four groups of ISIS-2, read twice. Shaded groups got the drug in question. Every patient helps to answer both questions.</figcaption>
</figure>
{{% lectures/table id="tbl-isis" %}}

<div class="table-scroll">

|                  | No aspirin | Aspirin |
|:-----------------|-----------:|--------:|
| No streptokinase |       13.2 |    10.7 |
| Streptokinase    |       10.4 |     8.0 |

</div>

<!--slot-->
Table 1: Deaths within five weeks, in every 100 patients of each group of ISIS-2.
{{% /lectures/table %}}
{{% lectures/walkthrough id="2" %}}
What did each drug do, read from one trial?
<!--slot-->

1.  For streptokinase, forget aspirin. Set all who got it against all who got
    its dummy.

    791 of 8,592 died: 9.2 in 100

    1,029 of 8,595 died: 12.0 in 100

2.  For aspirin, cut the same patients the other way.

    804 of 8,587 died: 9.4 in
    100

    1,016 of 8,600 died: 11.8 in
    100

3.  Subtract within each question.

    12.0 − 9.2 = 2.8

    11.8 − 9.4 = 2.5

{{% lectures/result %}}

Streptokinase prevented about 2.8 deaths in every 100 patients
(95% confidence interval 1.8 to 3.7), aspirin
about 2.5 (1.5 to 3.4).

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
# add up over the other drug
aggregate(cbind(deaths, patients) ~ streptokinase,
          data = isis, FUN = sum)
```

      streptokinase deaths patients
    1             0   1029     8595
    2             1    791     8592

``` r
aggregate(cbind(deaths, patients) ~ aspirin,
          data = isis, FUN = sum)
```

      aspirin deaths patients
    1       0   1016     8600
    2       1    804     8587

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Now suppose each drug had been given a trial of its own.

{{% lectures/keynumber %}}
17,187
<!--slot-->

more patients would have been needed to answer the second question just as
precisely. The factorial plan got it for nothing extra.

{{% /lectures/keynumber %}}

There is a price. "What aspirin does" was averaged over patients with and
without streptokinase. One number is a fair answer only if each drug does about
the same with the other as without. If not, the drugs **interact**. So we
look.

<figure id="fig-isis">
<img src="figures/fig-isis-1.svg" alt="Two lines falling from no streptokinase to streptokinase, roughly parallel. Without aspirin, deaths fall from 13.2 to 10.4 in 100. With aspirin they fall from 10.7 to 8.0." loading="lazy">
<figcaption>Figure 3: Deaths in 100 in the four groups of ISIS-2, with 95% confidence intervals. Streptokinase lowers the line by about as much with aspirin as without.</figcaption>
</figure>

In <a href="#fig-isis" class="quarto-xref">Figure 3</a> the lines run nearly side by side. Streptokinase saved
2.8 lives in 100 without aspirin and
2.7 with it. Both drugs together saved
5.2, close to the two savings added.

Statisticians also ask whether the two **odds ratios** multiply. The odds with
both drugs were 0.95 times what multiplying predicts (95%
confidence interval 0.78 to 1.15). That is
compatible with no interaction, and also with a modest one, because an
interaction [takes many more patients to see](/lectures/statistics/power/).
Streptokinase also brought more bleeding that needed a transfusion. And a trial
of the 1980s is not advice for today's ward.

{{% lectures/deeper %}}
The factorial trial as a model
<!--slot-->

With \(x_1 = 1\) for streptokinase, \(x_2 = 1\) for aspirin and \(\pi\) the
chance of death, a model for the four groups is

$$g(\pi) = \beta_0 + \beta_1 x_1 + \beta_2 x_2 + \beta_{12} x_1 x_2$$

With four groups and four coefficients it fits the data exactly. The last one
is the interaction, and what it means depends on the scale <span class="lc-nowrap">\(g\).</span> With
\(g\) the log odds, \(e^{\beta_{12}}\) is the ratio of odds ratios. With
<span class="lc-nowrap">\(g(\pi) = \pi\),</span> \(\beta_{12}\) is a difference of risk differences.

With risks under one half, two drugs that both work cannot add exactly on both
scales. Here the two predictions cannot be told apart: one predicts 8.4 deaths in 100
with both drugs and the other 7.9, the trial saw
8.0, and that figure alone has a standard error of
0.4. The risk difference interaction is 0.05
per 100, with a standard error of 0.94. Which scale to report
is a choice to make before the data, and the reporting guideline asks for the
interaction with its uncertainty.[^3]

As odds of dying, streptokinase gave 0.75 of the odds without it
(95% confidence interval 0.68 to 0.82), and
aspirin 0.77 (0.70 to
0.85). The paper puts these as odds reductions of 25% and
23%. If the odds ratios multiplied exactly in the long run, a trial
would land at least as far from 1 as ours about 58 times in
100 (p = 0.58).

**Why interactions are hard.** A main effect averages two comparisons, so it
halves their variance. An interaction is the difference of the same two, so it
doubles it. The ratio is 4, the standard error twice as large:

**Numbers needed to treat.** 100 divided by the deaths prevented per 100 gives
the patients to treat to prevent one death within five weeks: about
36 for streptokinase, 41 for
aspirin and 19 for both. Each holds for patients like
these, over five weeks, and carries the uncertainty of the difference under it.

{{% lectures/code %}}

``` r
y <- with(isis, cbind(deaths, patients - deaths))
logit <- glm(y ~ streptokinase * aspirin, binomial, data = isis)
round(exp(coef(logit))[-1], 3)
```

            streptokinase               aspirin streptokinase:aspirin 
                    0.764                 0.790                 0.945 

``` r
plain <- glm(y ~ streptokinase * aspirin,
             binomial(link = "identity"), data = isis)
round(100 * summary(plain)$coef[4, 1:2], 2) # per 100
```

      Estimate Std. Error 
          0.05       0.94 

``` r
# odds ratios multiplied, against risk differences added
or <- odds[2:3] / odds[1]
o <- odds[1] * prod(or)
c(multiply = 100 * o / (1 + o), add = r[2] + r[3] - r[1],
  seen = r[4])
```

    multiply      add     seen 
    8.415072 7.942713 7.991612 

``` r
main <- glm(y ~ streptokinase + aspirin, binomial, data = isis)
summary(logit)$coef[4, 2] / summary(main)$coef[2, 2]
```

    [1] 2.011718

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
isis <- read.csv("../../data/isis2.csv")
isis$per_100 <- 100 * isis$deaths / isis$patients
isis
```

      streptokinase aspirin patients deaths   per_100
    1             0       0     4300    568 13.209302
    2             1       0     4300    448 10.418605
    3             0       1     4295    461 10.733411
    4             1       1     4292    343  7.991612

``` r
asks <- c("Question 1: streptokinase?", "Question 2: aspirin?")
grid <- rbind(
  data.frame(isis, ask = asks[1], got = isis$streptokinase),
  data.frame(isis, ask = asks[2], got = isis$aspirin))
grid$ask <- factor(grid$ask, levels = asks)
grid$col <- factor(grid$aspirin, levels = 0:1,
                   labels = c("No aspirin", "Aspirin"))
grid$row <- factor(grid$streptokinase, levels = 1:0,
                   labels = c("Strepto-\nkinase",
                              "No strepto-\nkinase"))
ggplot(grid, aes(col, row)) +
  geom_tile(aes(fill = factor(got)), colour = "white",
            linewidth = 2) +
  geom_text(aes(label = num(patients), colour = factor(got))) +
  facet_wrap(~ask, ncol = 1) +
  scale_fill_manual(values = c("0" = "#dadbdb", "1" = "#0f7981"),
                    guide = "none") +
  scale_colour_manual(values = c("0" = "#161c26", "1" = "white"),
                      guide = "none") +
  scale_x_discrete(position = "top") +
  labs(x = NULL, y = NULL) +
  theme(panel.grid.major = element_blank())
```

{{% lectures/then %}}
What did each drug do, read from one trial?
{{% /lectures/then %}}

``` r
odds <- r / (100 - r)
c(sk_no_aspirin = r[1] - r[2], sk_with_aspirin = r[3] - r[4],
  both = r[1] - r[4])
```

      sk_no_aspirin sk_with_aspirin            both 
           2.790698        2.741799        5.217690 

``` r
ratio <- (odds[4] / odds[3]) / (odds[2] / odds[1])
se_ratio <- sqrt(sum(1 / c(isis$deaths,
                           isis$patients - isis$deaths)))
c(ratio = ratio, low = ratio * exp(-1.96 * se_ratio),
  high = ratio * exp(1.96 * se_ratio),
  p = 2 * pnorm(-abs(log(ratio)) / se_ratio))
```

        ratio       low      high         p 
    0.9453076 0.7761516 1.1513296 0.5760708 

``` r
four <- isis
four$se <- sqrt(r * (100 - r) / isis$patients)
four$x <- factor(isis$streptokinase, levels = 0:1,
  labels = c("No streptokinase", "Streptokinase"))
four$given <- factor(isis$aspirin, levels = 0:1,
                     labels = c("No aspirin", "Aspirin"))
ggplot(four, aes(x, per_100, colour = given, group = given)) +
  geom_line(aes(linetype = given), linewidth = 0.9) +
  geom_errorbar(aes(ymin = per_100 - 1.96 * se,
                    ymax = per_100 + 1.96 * se), width = 0.08) +
  geom_point(aes(shape = given), size = 3.5) +
  geom_text(aes(label = num(per_100, 1)), show.legend = FALSE,
            hjust = c(1.4, -0.4, 1.4, -0.4)) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981")) +
  expand_limits(y = c(6.5, 14.5)) +
  labs(x = NULL, y = "Deaths in 100", colour = NULL,
       linetype = NULL, shape = NULL) +
  theme(legend.position = "top")
```

{{% lectures/then %}}
The factorial trial as a model
{{% /lectures/then %}}
{{% /lectures/code %}}

## Compare like with like

A lottery makes groups equal on average, not every time. In the
exercise test that our patients took, the highest heart rate falls with age
(<a href="#fig-age" class="quarto-xref">Figure 4</a>). A lottery that
happens to put more young patients on one side tilts the comparison.

<figure id="fig-age">
<img src="figures/fig-age-1.svg" alt="Scatter plot of highest heart rate against age for the patients. The points form a broad cloud from about age 29 to 77, sloping downwards, with a straight line through it." loading="lazy">
<figcaption>Figure 4: Our heart patients, real data. Older patients tend to reach a lower heart rate, with much scatter around the line.</figcaption>
</figure>

So why leave age to luck? Pair patients of like age, and let the coin decide
only which of the two gets the drug.

{{% lectures/walkthrough id="3" %}}
What do pairs take away from the lottery?
<!--slot-->

1.  Take the first two patients aged 35 in the file, with highest heart rates of
    182 and 174, and the first two aged 65, with
    157 and 140. Two get a drug that does nothing, so the
    true gap is 0.

2.  A free lottery picks any two: 6 ways, with gaps up or down of
    these sizes.

    4.5, 12.5, 29.5

3.  In pairs, one young and one old get it: 4 ways.

    4.5, 12.5

4.  Average the distance from the truth, in beats a minute.

    free: 15.5

    in pairs: 8.5

{{% lectures/result %}}

The worst draw, both young patients on one side, can no longer happen. The
average miss falls from 15.5 to
8.5 beats a minute.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
young <- head(heart$thalach[heart$age == 35], 2)
old <- head(heart$thalach[heart$age == 65], 2)
y4 <- c(young, old)
two <- combn(4, 2) # every way to give two the drug
miss <- apply(two, 2, function(i) mean(y4[i]) - mean(y4[-i]))
mixed <- apply(two, 2, function(i) sum(i <= 2) == 1)
rbind(free_lottery = miss, in_pairs = ifelse(mixed, miss, NA))
```

                 [,1] [,2] [,3] [,4]  [,5]  [,6]
    free_lottery 29.5 12.5 -4.5  4.5 -12.5 -29.5
    in_pairs       NA 12.5 -4.5  4.5 -12.5    NA

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Drawing lots inside small groups of similar patients is **blocking**. A pair is
the smallest block. Those four were picked to make the point, so now take
everybody (one row appears twice, so 302) and **invent a
trial**: a drug that raises each patient's highest heart rate by 8 beats a
minute. We run it 5,000 times with a free lottery and 5,000 times in pairs.

<figure id="fig-blocks">
<img src="figures/fig-blocks-1.svg" alt="Two histograms of estimated effects, both bells centred on 8 beats a minute. The one from a free lottery is a little wider, with a standard deviation of 2.6, the one from pairs of like age a little narrower, with 2.4." loading="lazy">
<figcaption>Figure 5: A simulated trial on our patients’ real ages and heart rates. Both plans centre on the invented effect of 8 (line). Pairs of like age scatter a little less.</figcaption>
</figure>

The spread of the answers in <a href="#fig-blocks" class="quarto-xref">Figure 5</a> shrinks from 2.6 to
2.4 beats. It sounds small. In patients, about
260 in pairs do the work of 302 in a free lottery, a
saving of about 14 in 100. Age explains only part of the
story. Block on something that explains more, and the saving grows.

An old rule among experimenters says: block what you can, randomise what you
cannot. Then analyse what you did. A trial drawn in pairs, but read as two loose
groups, reports too wide an uncertainty and throws the saving away.

{{% lectures/deeper %}}
How much pairs save, and how lots are drawn in blocks
<!--slot-->

**Exactly, for one set of pairs.** Let the drug add the same \(\tau\) to
everyone, and let \(\delta_j\) be the difference between the two members of
pair \(j\) without it. In a trial of \(m\) pairs the estimate is
<span class="lc-nowrap">\(\tau + \frac{1}{m} \sum \pm \delta_j\),</span> each sign by its own coin, so

$$\operatorname{Var}_{\text{pairs}} = \frac{1}{m^2} \sum_{j=1}^{m} \delta_j^2$$

The free lottery has \(\operatorname{Var}_{\text{free}} = 2 S^2 / m\), from the
box above with <span class="lc-nowrap">\(n_1 = n_0 = m\).</span>

**In general.** For two patients of the same age, \(\delta_j^2\) is on average
twice the variance of the outcome at that age. If a straight line in age holds,
with correlation <span class="lc-nowrap">\(\rho\),</span> that variance is <span class="lc-nowrap">\(S^2 (1 - \rho^2)\),</span> and so

$$\frac{\operatorname{Var}_{\text{pairs}}}{\operatorname{Var}_{\text{free}}}
  \approx 1 - \rho^2$$

The **relative efficiency** of pairing is the reciprocal, <span class="lc-nowrap">\(1/(1 - \rho^2)\):</span>
how many free-lottery patients one paired patient is worth.

**The analysis follows the design.** In one paired trial the standard error
comes from the pairs' own differences. Here is one such trial both ways.

**Permuted blocks** draw patients as they arrive: in every four, two get each
treatment, in random order. **Stratification** runs a separate list of such
blocks for each kind of patient, here by sex and by age below or from 55.

The groups differ by at most two in each stratum. With a known block size the
last patient of a block can be guessed, so trials vary the size by lot and do
not announce it. Too many strata leave many half-filled blocks, and the balance
is lost again.

{{% lectures/code %}}

``` r
rho <- cor(people$age, people$thalach)
c(rho = rho, theory = 1 - rho^2,
  simulated = var(paired) / var(free))
```

           rho     theory  simulated 
    -0.3952352  0.8437891  0.8578574 

``` r
set.seed(3)
pair <- matrix(order(people$age, runif(n)), nrow = 2)
heads <- runif(n / 2) < 0.5
a <- ifelse(heads, pair[1, ], pair[2, ])
b <- ifelse(heads, pair[2, ], pair[1, ])
y <- people$thalach
y[a] <- y[a] + 8
c(pairs = t.test(y[a], y[b], paired = TRUE)$stderr,
  loose = t.test(y[a], y[b])$stderr)
```

       pairs    loose 
    2.370009 2.638875 

``` r
permuted <- function(n, size = 4) {
  lots <- replicate(ceiling(n / size),
                    sample(rep(c("A", "B"), size / 2)))
  lots[seq_len(n)]
}
kind <- interaction(
  ifelse(people$sex == 1, "men", "women"),
  ifelse(people$age >= 55, "55 or over", "under 55"), sep = ", ")
arm <- character(n)
set.seed(4)
for (k in levels(kind)) {
  arm[kind == k] <- permuted(sum(kind == k))
}
table(kind, arm)
```

                       arm
    kind                 A  B
      men, 55 or over   51 52
      women, 55 or over 28 28
      men, under 55     52 51
      women, under 55   20 20

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
ggplot(heart, aes(age, thalach)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = "#8a4b00") +
  labs(x = "Age (years)", y = "Highest heart rate (a minute)")
```

{{% lectures/then %}}
What do pairs take away from the lottery?
{{% /lectures/then %}}

``` r
people <- unique(heart) # one row appears twice
n <- nrow(people)
trial <- function(paired) {
  if (paired) { # neighbours in age; ties broken by lot
    pair <- matrix(order(people$age, runif(n)), nrow = 2)
    heads <- runif(n / 2) < 0.5
    drug <- ifelse(heads, pair[1, ], pair[2, ])
  } else {
    drug <- sample(n, n / 2)
  }
  y <- people$thalach
  y[drug] <- y[drug] + 8 # the invented effect
  mean(y[drug]) - mean(y[-drug])
}
set.seed(2)
free <- replicate(5000, trial(FALSE))
paired <- replicate(5000, trial(TRUE))
c(free = sd(free), paired = sd(paired))
```

        free   paired 
    2.627966 2.434037 

``` r
plans <- c("Free lottery", "Pairs of like age")
runs <- data.frame(estimate = c(free, paired),
  plan = factor(rep(plans, each = 5000), levels = plans))
ggplot(runs, aes(estimate)) +
  geom_histogram(binwidth = 0.5) +
  geom_vline(xintercept = 8, linewidth = 0.8) +
  facet_wrap(~plan, ncol = 1) +
  labs(x = "Estimated effect (beats a minute)", y = "Trials")
```

{{% lectures/then %}}
How much pairs save, and how lots are drawn in blocks
{{% /lectures/then %}}
{{% /lectures/code %}}

## The patient as their own control

The closest block of all is one person. In a **crossover** trial each patient
gets both treatments, one after the other, and the lottery decides only the
order. Differences between people drop out of the comparison, as they do in the
[paired test](/lectures/biostatistics/par-meandiff/).

Two things can spoil it. The first drug may still be working when the second
starts, which is **carry-over**, and a pause between them (a washout) is meant
to prevent it. And patients may get better or worse with time whatever they
take, the **period effect**. With half the patients drawn into each order, time
favours neither drug.

The design suits complaints that last and treatments that wear off, such as
painkillers for sore joints. It is wrong for anything that can be cured, or
where patients are likely to die during the trial.[^4] Nobody has two heart attacks
to order, so ISIS-2 could not have been one.

{{% lectures/deeper %}}
The crossover sum, and the Latin square
<!--slot-->

We **simulate** 40 patients, half in order AB and half in BA. Blood pressure
has a level of its own in each person, falls by 3 mm Hg in the second period
whatever they take, and is 6 mm Hg lower on B than on A.

**Why half differences.** With \(\tau\) the effect of B, \(\pi\) that of the
second period and no carry-over, half of (first minus second) has mean
\((-\tau - \pi)/2\) in order AB and \((\tau - \pi)/2\) in order BA. The
difference of the two is <span class="lc-nowrap">\(\tau\):</span> the period has gone, and each person's level
went when we subtracted their own readings.

This one trial puts B 6.6 mm Hg below A, and the built-in
test and the model with person, period and drug agree. The truth is 6, and over
2,000 trials the estimates average 6.0.

**Carry-over.** If A leaves \(\lambda_A\) behind in the second period and B
leaves <span class="lc-nowrap">\(\lambda_B\),</span> the same sum returns
<span class="lc-nowrap">\(\tau + (\lambda_A - \lambda_B)/2\).</span> When B leaves a fall of 4 behind, the
trials put it only 4.0 below A, instead of 6. Testing
for
carry-over first, and then
choosing the analysis by the result, gives biased answers, as the guideline for
reporting crossover trials warns. The guard is
a washout long enough on grounds of pharmacology.

**The saving.** If two readings of one person have correlation <span class="lc-nowrap">\(\rho\),</span> a
crossover needs about \((1 - \rho)/2\) times as many patients as a two-group
trial,
for equal precision and no carry-over: a quarter when <span class="lc-nowrap">\(\rho = 0.5\).</span>

**Three treatments or more.** A **Latin square** gives each treatment once to
each group and once in each period.

In this square B always follows A and never the other way. To balance what
follows what, three treatments need all six orders.

{{% lectures/code %}}

``` r
m <- 20
ab <- rep(c(TRUE, FALSE), each = m) # who has A first
one_trial <- function(left_by_b = 0) {
  level <- rnorm(2 * m, 150, 15)
  first <- level - 6 * (!ab) + rnorm(2 * m, 0, 6)
  second <- level - 3 - 6 * ab + left_by_b * (!ab) +
    rnorm(2 * m, 0, 6)
  data.frame(first, second)
}
estimate <- function(d) { # B minus A
  half <- (d$first - d$second) / 2
  mean(half[!ab]) - mean(half[ab])
}
set.seed(4)
d <- one_trial()
half <- (d$first - d$second) / 2
c(estimate = estimate(d))
```

     estimate 
    -6.588692 

``` r
t.test(half[!ab], half[ab], var.equal = TRUE)$conf.int
```

    [1] -8.983820 -4.193565
    attr(,"conf.level")
    [1] 0.95

``` r
# the same from a model with person, period and drug
long <- data.frame(y = c(d$first, d$second),
  id = factor(rep(seq_len(2 * m), 2)),
  period = factor(rep(1:2, each = 2 * m)),
  drug = c(ifelse(ab, "A", "B"), ifelse(ab, "B", "A")))
fit <- lm(y ~ id + period + drug, data = long)
coef(fit)[["drugB"]]
```

    [1] -6.588692

``` r
# 2,000 such trials, without and with carry-over from B
set.seed(5)
clean <- replicate(2000, estimate(one_trial()))
leaky <- replicate(2000, estimate(one_trial(left_by_b = -4)))
c(clean = mean(clean), with_carry_over = mean(leaky))
```

              clean with_carry_over 
          -6.000999       -4.027088 

``` r
square <- sapply(0:2, function(s) {
  c("A", "B", "C")[(0:2 + s) %% 3 + 1]
})
dimnames(square) <- list(group = 1:3, period = 1:3)
square
```

         period
    group 1   2   3  
        1 "A" "B" "C"
        2 "B" "C" "A"
        3 "C" "A" "B"

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## Lotteries leak

All of this rests on chance deciding, and nothing else. Picture the doctor
enrolling patients with a stack of envelopes, the next treatment inside each.
Held to the window, one shows "dummy". The patient looks poorly. Perhaps
enrol them tomorrow instead?

Each such kindness moves sicker patients to one side. The groups are now chosen,
not drawn, and a test built on the lottery answers for a lottery that never
happened. The cure is **allocation concealment**: whoever enrols a patient
cannot know what comes next. A central telephone or computer does it, or sealed
opaque envelopes kept away from where patients join, as in Ghana. This is not blinding,
which hides the treatment after it is given.

It matters. A study of 250 trials found that where concealment was poor,
effects (as odds ratios) were overstated by 41% on average.[^5] Later,
larger work found it mainly where somebody had to judge the outcome, with little
sign of it for plain ones such as death.[^6]

## What we tell the doctor

> Yes. In ISIS-2 a second lottery did the work of
> 17,187 more patients, because the two drugs did not get
> much in each other's way. Pairs of like age would save about
> 14 patients in 100 on our exercise test, and a
> crossover can save more where the illness allows it. Analyse the trial the way
> you drew the lots, and keep the next lot hidden.

"And if the drugs do get in each other's way?"

"Then you have learned something that two separate trials would never have told
you, and you need more patients to learn it well."

Some **adaptive** plans let a trial change while it runs, say by dropping a
group, under rules written before the first patient. The doctor has written none. The trial is running, and
the doctor would like "just a quick look" at the results, once a month. That is
[Looking Too Often](/lectures/statistics/multiplicity/).

[^1]: Ogedegbe, G., Plange-Rhule, J., Gyamfi, J., and others (2018). Health
    insurance coverage with or without a nurse-led task shifting strategy for
    hypertension control: A pragmatic cluster randomized trial in Ghana. *PLOS
    Medicine*, 15(5), e1002561. <https://doi.org/10.1371/journal.pmed.1002561>.
    Data (CC0): <https://zenodo.org/records/4949370>.

[^2]: ISIS-2 Collaborative Group (1988). Randomised trial of intravenous
    streptokinase, oral aspirin, both, or neither among 17,187 cases of
    suspected acute myocardial infarction: ISIS-2. *The Lancet*, 332(8607),
    349-360. <https://doi.org/10.1016/S0140-6736(88)92833-4>

[^3]: Kahan, B. C., Hall, S. S., Beller, E. M., and others (2023).
    Reporting of factorial randomized trials: extension of the CONSORT 2010
    statement. *JAMA*, 330(21), 2106-2114.
    <https://doi.org/10.1001/jama.2023.19793>

[^4]: Dwan, K., Li, T., Altman, D. G., & Elbourne, D. (2019). CONSORT 2010
    statement: extension to randomised crossover trials. *BMJ*, 366, l4378.
    <https://doi.org/10.1136/bmj.l4378>

[^5]: Schulz, K. F., Chalmers, I., Hayes, R. J., & Altman, D. G. (1995).
    Empirical evidence of bias. *JAMA*, 273(5), 408-412.
    <https://doi.org/10.1001/jama.273.5.408>. On how people get round
    concealment: Schulz, K. F., & Grimes, D. A. (2002), *The Lancet*,
    359(9306), 614-618. <https://doi.org/10.1016/S0140-6736(02)07750-4>

[^6]: Wood, L., Egger, M., Gluud, L. L., and others (2008). Empirical
    evidence of bias in treatment effect estimates in controlled trials with
    different interventions and outcomes: meta-epidemiological study. *BMJ*,
    336(7644), 601-605. <https://doi.org/10.1136/bmj.39465.451748.AD>
