---
title: Is This the Same Person?
description: >-
  Two printouts carry one name and two birthdays. We try the identity number,
  then exact names and dates, then points for every clue that agrees, and ask
  who is still missed. All on simulated registers.
date: 2023-07-29T00:00:00.000Z
weight: 150
tags:
  - record-linkage
  - r
  - interoperability
math: true
params:
  kind: lecture
---


The records officer puts three printouts on the doctor's desk. All say Yohanes
Saputra, all say male. One comes from the clinic and two from the health
centre, and neither of those two has the clinic's birthday.

"Same man," says the doctor, pointing at the two from village
71.

"Born on two different days," says the records officer. "Show me."

{{% lectures/table id="tbl-pair" %}}

<div class="table-scroll">

| From          | Born            | Village |
|:--------------|:----------------|--------:|
| Clinic        | 2 July 1983     |      71 |
| Health centre | 7 February 1983 |      71 |
| Health centre | 17 March 1976   |      90 |

</div>

<!--slot-->
Table 1: One name, three printouts. Simulated registers.
{{% /lectures/table %}}

A **register** is the list of people that a place keeps for itself. Ours are
**simulated**: people, names and identity numbers are invented. That buys us
one thing no real file has. The script noted who each record truly belongs to.
We cover that column while we work, and peek to mark our answers.

[The last chapter](/lectures/interoperability/context/) found a heart attack
that belonged to somebody's mother. Today a whole record may belong to
somebody else. How do you know that two records belong to one person?

{{% lectures/code %}}

``` r
reg <- read.csv("../files/registers.csv",
                colClasses = c(number = "character"))
clinic <- reg[reg$register == "clinic", ]
centre <- reg[reg$register == "centre", ]
saputra <- reg[reg$record %in% c(273, 341, 466), ]
saputra[, c("register", "name", "born", "village")]
```

        register            name       born village
    273   clinic Yohanes Saputra 1983-07-02      71
    341   centre Yohanes Saputra 1983-02-07      71
    466   centre Yohanes Saputra 1976-03-17      90

{{% /lectures/code %}}

## Use the number

The clinic and the health centre have 254 people in common. A
computer can lay every clinic record beside every centre record, which gives
150,639 pairs. In 254 of them the two records are one
person: call those the **true pairs**. All the others are two strangers.

The first idea needs no thought. Link two records when their identity numbers
are equal.

This finds 160 of the true pairs. In
83 of the others at least one record has no number. In
11 the two numbers differ: 7 times two digits
changed places under somebody's fingers, and 4 times the
number is another one altogether.

Missing people is not the worst of it. The rule also joins
3 pairs of strangers. It declares, for one, that a
man called Ahmad Prasetyo and a woman called Aminah are
one person,
because somebody gave a number that was not their own. Merge them, and her
allergy to a medicine, say, now stands in his record. Joining two people is a
**false match**. Leaving one person in two is a **missed match**.

{{% lectures/deeper %}}
Why the number is read as text
<!--slot-->

A number of 16 digits is longer than R, and many other programs, can hold
exactly when they treat it as a number. Read as numbers, some identity numbers
quietly change their last digits.

Here 372 of 770 numbers would change.
Nobody calculates with an identity number. Store it as text, and check that
the spreadsheet on the way does so too.

{{% lectures/code %}}

``` r
typed <- reg$number[reg$number != ""]
as_number <- sprintf("%.0f", as.numeric(typed))
sum(as_number != typed)
```

    [1] 372

``` r
c(typed[as_number != typed][1], as_number[as_number != typed][1])
```

    [1] "9999617767147719" "9999617767147720"

{{% /lectures/code %}}
{{% /lectures/deeper %}}

So the number is not enough. What else does a person carry?

{{% lectures/code %}}

``` r
# every clinic record beside every health centre record
i <- rep(seq_len(nrow(clinic)), times = nrow(centre))
j <- rep(seq_len(nrow(centre)), each = nrow(clinic))
a <- clinic[i, ]
b <- centre[j, ]
truth <- a$person == b$person   # the covered column
nrow(a)
```

    [1] 150639

``` r
sum(truth)
```

    [1] 254

``` r
by_number <- a$number != "" & a$number == b$number
sum(by_number & truth)    # true pairs found
```

    [1] 160

``` r
sum(by_number & !truth)   # strangers joined
```

    [1] 3

``` r
empty <- a$number == "" | b$number == ""
differs <- truth & !empty & a$number != b$number
# the same digits in another order: two of them changed places
digits <- function(x) {
  vapply(strsplit(x, ""),
         function(z) paste(sort(z), collapse = ""), "")
}
swapped <- digits(a$number[differs]) == digits(b$number[differs])
c(empty = sum(truth & empty), differs = sum(differs),
  swapped = sum(swapped))
```

      empty differs swapped 
         83      11       7 

``` r
wrong <- which(by_number & !truth)
shown <- c("name", "born", "sex", "village")
a[wrong[1], shown]
```

                    name       born  sex village
    81.13 Ahmad Prasetyo 1997-05-29 male      37

``` r
b[wrong[1], shown]
```

             name       born    sex village
    351.80 Aminah 1975-04-17 female      90

{{% lectures/then %}}
Why the number is read as text
{{% /lectures/then %}}
{{% /lectures/code %}}

## Then the name

A name, a date of birth and a sex need no card. Link two records when all
three are exactly the same.

This finds 195 true pairs and joins
no
strangers. It beats the number, and still misses
59.

In 33 of those pairs the names differ: letters changed places,
Susanto into Ssuanto, or the spelling changed, Yusuf into Jusuf. In
28 the birth dates differ: 6 have day and month
turned round, and 22 give another year.
2 pairs have both faults. And
16% of our records carry one name only, such
as Susanto, which a form with two boxes does not know what to do with.

1 January, typed when nobody knows the day, splits none of our true pairs,
since both places were told the same. It does give strangers a birthday in
common.

Let either rule be enough to link, and we find
228 true pairs, still miss 26, and
keep all 3 false matches. A rule that answers yes or
no cannot say "probably". We need something that can.

{{% lectures/code %}}

``` r
by_name <- a$name == b$name & a$born == b$born & a$sex == b$sex
sum(by_name & truth)
```

    [1] 195

``` r
sum(by_name & !truth)
```

    [1] 0

``` r
x <- a[truth, ]
y <- b[truth, ]
name_off <- x$name != y$name
born_off <- x$born != y$born
part <- function(d, from, to) substr(d, from, to)
turned <- born_off & part(x$born, 1, 4) == part(y$born, 1, 4) &
  part(x$born, 6, 7) == part(y$born, 9, 10) &
  part(x$born, 9, 10) == part(y$born, 6, 7)
year_off <- born_off & part(x$born, 1, 4) != part(y$born, 1, 4)
jumbled <- name_off & digits(x$name) == digits(y$name)
c(name = sum(name_off), jumbled = sum(jumbled),
  born = sum(born_off), turned = sum(turned),
  year_off = sum(year_off), both = sum(name_off & born_off))
```

        name  jumbled     born   turned year_off     both 
          33       19       28        6       22        2 

``` r
either <- by_number | by_name
c(found = sum(either & truth), missed = sum(!either & truth),
  strangers = sum(either & !truth))
```

        found    missed strangers 
          228        26         3 

{{% /lectures/code %}}

## Weigh the clues

A detective rarely has one clue that settles the case. Brown shoes mean
little, because half the town wears them. A limp and a green hat mean far
more.

So take each clue about a pair of records and ask two questions. Among true
pairs, how often does it agree? Among strangers, how often does it agree by
chance?

Sex agrees in practically every true pair, and also in every second pair of
strangers. It is a poor clue. The village agrees in
96% of true pairs and 1.1% of
stranger pairs, which is a good one.

Divide the first share by the second to see how loudly a clue speaks. So that
clues can be added, we count doublings. One **point** means that what we see
is twice as common among true pairs as among strangers, two points four times,
ten points about a thousand times. A clue that disagrees usually earns points
below zero.

This is **probabilistic record linkage**, set out by Fellegi and Sunter in
1969[^1] and described for large health files by Jaro.[^2] We take the
shares from the covered column. A real project has to estimate them.

Take a pair that both rules missed: Susnato at the clinic, Susanto at the
health centre, both male, born 1 January 1959, village 24. Only the clinic has
a number.

{{% lectures/walkthrough id="1" %}}
Are Susnato and Susanto one person?
<!--slot-->

1.  The names are one or two letters apart, which happens in this share of
    true pairs and of strangers.

    11.2% / 0.29% = 39 times

    5.3 points

2.  Day and month agree, as in 90% of true pairs. But this
    day is 1 January, which 31 of the 447
    health centre records carry.

    89.6% / 6.9% = 13 times

    3.7 points

3.  The year agrees: 91% of true pairs, 1.8%
    of strangers.

    5.7 points

4.  Sex and village agree. A missing number says nothing, for or against.

    1.0 and 6.4 and 0 points

5.  Add them up.

    5.3 + 3.7 + 5.7 + 1.0 + 6.4 = 22.1

{{% lectures/result %}}

With 22.1 points, what we see is over
4 million times more common among true pairs
than among strangers. The covered column says: one person.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
k <- which(a$record == 192 & b$record == 468)
a[k, c("name", "born", "sex", "village", "number")]
```

               name       born  sex village           number
    192.130 Susnato 1959-01-01 male      24 9969203643058426

``` r
b[k, c("name", "born", "sex", "village", "number")]
```

               name       born  sex village number
    468.191 Susanto 1959-01-01 male      24       

``` r
jan <- mean(day == "01-01")
round(pts[k, ], 1)
```

     number    name     day    year     sex village 
        0.0     5.3     3.7     5.7     1.0     6.4 

``` r
round(score[k], 1)
```

    [1] 22.1

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Millions sound like proof, but they are not yet a probability. Strangers
outnumber true pairs about 592 to 1 here, so a
pair needs a little over 9 points
to be even an even bet. The sum also supposes that every clue is a separate
witness. Hold that thought until the twins arrive.

Notice that 1 January earned only 3.7 points, where a day found
on one health centre record would have earned
8.6. Names behave alike: a shared
rare thing tells more than a shared common one.

{{% lectures/table id="tbl-worth" %}}

<div class="table-scroll">

| Clue            | Agrees | Nearly | Differs |
|:----------------|-------:|-------:|--------:|
| Identity number |   14.7 |        |    -3.9 |
| Name            |    8.1 |    5.3 |    -5.5 |
| Day and month   |    6.9 |        |    -3.3 |
| Year of birth   |    5.7 |        |    -3.5 |
| Sex             |    1.0 |        |    -8.0 |
| Village         |    6.4 |        |    -4.6 |

</div>

<!--slot-->
Table 2: Typical points for each clue. A rare name or day earns more than this, a common one less.
{{% /lectures/table %}}
{{% lectures/deeper %}}
The sum as a formula
<!--slot-->

For one clue, let \(m\) be the share of true pairs that give a certain answer
(same, nearly, different) and \(u\) the share of stranger pairs that give it.
The points of that answer are

$$w = \log_2 \frac{m}{u}$$

and the score of a pair is the sum over its clues,

$$S = w_1 + w_2 + \dots + w_6$$

Adding logarithms is multiplying ratios, and that is right only if the clues
are independent of one another among true pairs, and again among strangers.
They never quite are.

The odds that a pair with score \(S\) is a true pair are, under the same
assumption,

$$\text{odds} = \frac{p}{1 - p} \times 2^{S}$$

where \(p\) is the share of true pairs among all pairs. For a name, and for day
and month, that agree we replaced \(u\) by the share of health centre records
that carry the very value in question.

{{% /lectures/deeper %}}

The shares themselves can be had without peeking.

{{% lectures/deeper %}}
Finding the shares without knowing the truth
<!--slot-->

Start with a guess of the shares. With it, work out for each pair the chance
that it is a true pair. With those chances, count the shares again. Repeat
until nothing moves. This is the **EM algorithm**, the usual tool for the
job, and the one that Jaro's paper describes.

<div class="table-scroll">

| Clue that agrees | From truth | Estimated |
|:-----------------|-----------:|----------:|
| Identity number  |       14.7 |      14.6 |
| Name             |        8.1 |       8.0 |
| Day and month    |        6.9 |       6.9 |
| Year of birth    |        5.7 |       5.7 |
| Sex              |        1.0 |       1.0 |
| Village          |        6.4 |       6.5 |

</div>

Without seeing the covered column it believes in 264 true
pairs, against 254, and its points come close. It worked well
here, where the clues are good. With poor clues it can settle on the wrong two
groups, so look at the pairs it picks.

{{% lectures/code %}}

``` r
key <- do.call(paste, seen)     # pairs that answer alike
once <- !duplicated(key)
n <- as.vector(table(factor(key, levels = key[once])))
x <- do.call(cbind, lapply(names(seen), function(clue)
  sapply(levels_of(clue), function(v) seen[[clue]][once] == v)))
level <- lapply(names(seen), levels_of)
clue_of <- rep(names(seen), lengths(level))
same <- unlist(level) == "same"
p <- 0.01                       # share of true pairs: a guess
m1 <- ifelse(same, 0.9, 0.1)    # shares among true pairs
u1 <- ifelse(same, 0.1, 0.9)    # and among strangers
shares <- function(weight) {
  s <- colSums(x * weight) + 0.5
  s / ave(s, clue_of, FUN = sum)
}
for (step in 1:100) {
  yes <- p * exp(x %*% log(m1))
  no <- (1 - p) * exp(x %*% log(u1))
  g <- as.vector(yes / (yes + no))  # chance of each pattern
  p <- sum(n * g) / sum(n)
  m1 <- shares(n * g)
  u1 <- shares(n * (1 - g))
}
estimated <- log2(m1 / u1)[same]
round(p * sum(n))               # true pairs it believes in
```

    [1] 264

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Now every pair has a score. Where does yes begin?

{{% lectures/code %}}

``` r
# adist counts the letters to add, drop or change
apart <- adist(clinic$name, centre$name)[cbind(i, j)]
answer <- function(same) ifelse(same, "same", "other")
seen <- data.frame(
  number = ifelse(empty, "empty", answer(a$number == b$number)),
  name = ifelse(apart == 0, "same",
                ifelse(apart <= 2, "close", "other")),
  day = answer(substr(a$born, 6, 10) == substr(b$born, 6, 10)),
  year = answer(substr(a$born, 1, 4) == substr(b$born, 1, 4)),
  sex = answer(a$sex == b$sex),
  village = answer(a$village == b$village)
)
```

``` r
levels_of <- function(clue) {
  c("same", if (clue == "name") "close", "other")
}
# half a pair is added to each count, so that no share is zero
share <- function(x, levels) {
  n <- table(factor(x, levels))
  setNames(as.vector((n + 0.5) / sum(n + 0.5)), levels)
}
m <- u <- list()
for (clue in names(seen)) {
  m[[clue]] <- share(seen[[clue]][truth], levels_of(clue))
  u[[clue]] <- share(seen[[clue]][!truth], levels_of(clue))
}
round(100 * c(true = m$sex["same"], stranger = u$sex["same"]), 1)
```

        true.same stranger.same 
             99.8          50.0 

``` r
round(100 * c(true = m$village["same"],
              stranger = u$village["same"]), 1)
```

        true.same stranger.same 
             95.9           1.1 

``` r
worth <- Map(function(m, u) log2(m / u), m, u)
pts <- sapply(names(seen), function(clue) {
  p <- unname(worth[[clue]][seen[[clue]]])
  ifelse(is.na(p), 0, p)          # an empty number says nothing
})
# a name, and a day and month, count by how common they are
common <- function(all, x) as.vector(table(all)[x]) / length(all)
s <- seen$name == "same"
pts[s, "name"] <- log2(m$name["same"] /
                         common(centre$name, b$name[s]))
day <- substr(centre$born, 6, 10)
s <- seen$day == "same"
pts[s, "day"] <- log2(m$day["same"] /
                        common(day, substr(b$born[s], 6, 10)))
score <- rowSums(pts)
```

{{% lectures/then %}}
Are Susnato and Susanto one person?
{{% /lectures/then %}}

``` r
w <- function(clue, level) {
  if (level %in% names(worth[[clue]])) {
    num(worth[[clue]][level], 1)
  } else ""
}
clue <- c("number", "name", "day", "year", "sex", "village")
table_of_points <- data.frame(
  clue = clue,
  agrees = sapply(clue, w, "same"),
  nearly = sapply(clue, w, "close"),
  differs = sapply(clue, w, "other"),
  row.names = NULL
)
table_of_points
```

         clue agrees nearly differs
    1  number   14.7           -3.9
    2    name    8.1    5.3    -5.5
    3     day    6.9           -3.3
    4    year    5.7           -3.5
    5     sex    1.0           -8.0
    6 village    6.4           -4.6

{{% lectures/then %}}
Finding the shares without knowing the truth
{{% /lectures/then %}}
{{% /lectures/code %}}

## Two lines and a pile

We score all 150,639 pairs. Most strangers land far below zero.
<a href="#fig-points" class="quarto-xref">Figure 1</a> shows the rest.

<figure id="fig-points">
<img src="figures/fig-points-1.svg" alt="Two histograms of points, one above the other. Pairs that are one person lie mostly between 25 and 45 points, with a few below. Pairs of two different people lie mostly below 8 points, with a small group between 20 and 27, short of the second dashed line at 28." loading="lazy">
<figcaption>Figure 1: Pairs that scored above zero, in the simulated registers. Left of the first dashed line nothing is linked, right of the second everything is.</figcaption>
</figure>

One line cannot do the job, so we draw two. Above 28 points there is no
stranger, and 180 true pairs are linked without
anybody looking. Below 8 we link nothing, at the price of
8 true pairs. What lies between goes to a
person. The theory of 1969 already had these three answers: link, no link and
possible link.

{{% lectures/keynumber %}}
79
<!--slot-->

pairs out of 150,639 need a person:
66 true pairs and
13 pairs of strangers.

{{% /lectures/keynumber %}}

Yohanes Saputra of village 71 is in that pile, with
17.5 points: enough for a second look, not enough for the
computer to say yes. The third printout, from village
90, scores below zero
against the clinic's: another man. If the person looking judges every pair rightly, which is
generous, we find 246 of the 254 and
join no strangers. The strangers in the pile are the hard part, because all
13 pairs of them are twins.

{{% lectures/table id="tbl-twins" %}}

<div class="table-scroll">

|                | Clinic           | Health centre    |
|:---------------|:-----------------|:-----------------|
| Name           | Rini Lestari     | Rina Lestari     |
| Born           | 17 February 1966 | 17 February 1966 |
| Village        | 66               | 66               |
| Number ends in | 1904             | 4973             |

</div>

<!--slot-->
Table 3: Two sisters, not one woman. Simulated registers.
{{% /lectures/table %}}

Rini and Rina are one letter apart, which our sum takes for a slip of the
keys. The numbers differ, but that costs only
3.9 points, since one person too can turn up with
two numbers. The sisters score 22.1, as much as Susnato and
Susanto, who are one person. No line through the points separates the two
cases. The witnesses were not separate: twins share birthday, village and
family name for one reason. Somebody has to ask them.

Where the lines go depends on which mistake you can afford. In care, a false
match puts another person's allergy into a record, and a missed match hides
the patient's own. In counting, a false match turns two people into one, and a
missed match counts one person twice. We placed our lines knowing the truth. A real team reads samples
of pairs near them and moves them until it can live with what it sees.[^3]

{{% lectures/takeaway %}}

A score ranks the pairs. People decide what counts as yes.

{{% /lectures/takeaway %}}

So 8 pairs are lost. Lost at random?

{{% lectures/code %}}

``` r
lower <- 8
upper <- 28
zone <- cut(score, c(-Inf, lower, upper, Inf), right = FALSE,
            labels = c("no link", "a person looks", "link"))
table(zone, truth)
```

                    truth
    zone              FALSE   TRUE
      no link        150372      8
      a person looks     13     66
      link                0    180

``` r
library(ggplot2)
kinds <- c("One person", "Two different people")
above <- data.frame(
  score = score[score > 0],
  kind = factor(kinds[2 - truth[score > 0]], kinds)
)
ggplot(above, aes(score, fill = kind)) +
  geom_histogram(binwidth = 2, boundary = 0,
                 show.legend = FALSE) +
  geom_vline(xintercept = c(lower, upper), linetype = "dashed") +
  facet_wrap(~kind, ncol = 1) +
  scale_fill_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = "Points", y = "Pairs")
```

``` r
k_y <- which(a$record == 273 & b$record == 341)
k_z <- which(a$record == 273 & b$record == 466)
round(pts[k_y, ], 1)
```

     number    name     day    year     sex village 
        0.0     7.6    -3.3     5.7     1.0     6.4 

``` r
round(score[c(k_y, k_z)], 1)
```

    [1] 17.5 -6.6

``` r
truth[c(k_y, k_z)]
```

    [1]  TRUE FALSE

``` r
k_t <- which(a$record == 112 & b$record == 384)
a[k_t, c("name", "born", "village", "number")]
```

                   name       born village           number
    112.46 Rini Lestari 1966-02-17      66 9903195996861904

``` r
b[k_t, c("name", "born", "village", "number")]
```

                    name       born village           number
    384.111 Rina Lestari 1966-02-17      66 9990219733444973

``` r
round(score[k_t], 1)
```

    [1] 22.1

``` r
# are all the strangers in the pile twins?
s <- which(zone == "a person looks" & !truth)
family <- function(name) sub(".* ", "", name)
sum(a$born[s] == b$born[s] & a$village[s] == b$village[s] &
      family(a$name[s]) == family(b$name[s]))
```

    [1] 13

{{% /lectures/code %}}

## Who gets missed

A second simulated file sorts the district's households into five equal groups
from poorest to richest. <a href="#fig-wealth" class="quarto-xref">Figure 2</a> shows the true pairs that each method
misses, group by group.

<figure id="fig-wealth">
<img src="figures/fig-wealth-1.svg" alt="Two bar charts. Linking by number alone misses about half of the true pairs in the three poorer groups and about one in five in the two richer groups. Points and a person miss a few per cent in the three poorer groups and none in the two richer." loading="lazy">
<figcaption>Figure 2: Share of true pairs missed, by household wealth, in the simulated district. The lower panel supposes that the person at the desk never errs.</figcaption>
</figure>

By number alone, the three poorer groups lose about half of their true pairs,
the two richer about one in five, mostly because the poorer more often have no
number. With points and a person, 8 pairs are
still lost, all in the three poorer groups. We wrote into the script that the
poor lack papers more often, so this proves nothing about any real place. It
shows what to look for. Harron and others warn that deprived groups can link
less well, and then results lean towards everybody else.

So ask for more than one percentage. The GUILD guidance lists, among other
things, how many records were and were not linked, how the two sorts differ,
what method was used, and how the error rates were estimated.[^4]

{{% lectures/code %}}

``` r
district <- read.csv("../../data/district.csv")
wealth <- district$wealth[match(a$person[truth], district$person)]
round(100 * tapply(!by_number[truth], wealth, mean))
```

     1  2  3  4  5 
    49 45 55 19 21 

``` r
round(100 * tapply(score[truth] < lower, wealth, mean))
```

    1 2 3 4 5 
    7 4 6 0 0 

``` r
round(100 * tapply(empty[truth], wealth, mean))
```

     1  2  3  4  5 
    47 45 47 16 13 

``` r
table(wealth[score[truth] < lower])
```

    1 2 3 
    3 2 3 

``` r
ways <- c("Number alone", "Points and a person")
groups <- c("poorest", "second", "middle", "fourth", "richest")
lost <- data.frame(
  way = factor(rep(ways, each = 5), ways),
  group = factor(rep(groups, 2), rev(groups)),
  share = 100 * c(tapply(!by_number[truth], wealth, mean),
                  tapply(score[truth] < lower, wealth, mean))
)
ggplot(lost, aes(share, group)) +
  geom_col(fill = "#0f7981") +
  geom_text(aes(label = paste0(round(share), "%")),
            hjust = -0.2) +
  facet_wrap(~way, ncol = 1) +
  scale_x_continuous(limits = c(0, 70)) +
  labs(x = "True pairs missed (%)", y = NULL)
```

{{% /lectures/code %}}

## On Monday

A hospital keeps its answers in a **master patient index**: one list that
says, for each person, under which record number each department knows them.

FHIR (Fast Healthcare Interoperability Resources) is a standard for passing
[health records around](/lectures/interoperability/resources/). Its release R4
(2019) describes such an index and how to ask it: send what you know about a
patient, and get back candidates, each with a score from 0 to 1 and a grade of
certain, probable, possible or certainly not.[^5] That is two lines and a
pile, written into a standard.

The standard also lets one record say that another has replaced it, without
erasing anything. Prefer that to pouring two records into one. Once two are
mixed, new results land in the mixture, and splitting it again is hard.

The cheapest linkage happens earlier, at the desk:

- Ask people to spell their name and say their date of birth. If you read it
  out and ask whether it is right, you will mostly hear yes.
- If only the year of birth is known, write only the year, which FHIR allows.
  1 January is not a way of saying "not known".
- Never link on a number alone.
- Note in both records that a person is a twin.
- Report an error to the place that holds the record, or it will be back.

Sensible people disagree on a larger remedy, one national identity number in
every health record. Present and typed right, it spares much of this work. It
also ties a diagnosis to everything else that the number opens.

Our own counts say only how well the method suits the script that made the
faults. In a real register, both kinds of error have to be estimated from
pairs that people check.

The records officer telephones the man in village 71, then
files the three
printouts, two together and one apart. One person, one record. Is what it says
any good? That is [Good Enough for What?](/lectures/interoperability/quality/).

{{% lectures/deeper %}}
Fewer comparisons, one partner each
<!--slot-->

Every record beside every record grows fast: ten times the records, a hundred
times the pairs. Large projects compare only pairs that already share
something, which is called **blocking**.

Keeping the pairs that share a village or a birth year leaves
4,517 of 150,639, and here still
254 of the 254 true pairs. A pair that differs in
both would never be seen.

A second trick uses the fact that a person has one record in each of these two
files. Take the pairs from the highest score down, and let no record be used
twice.

Linking every pair above the lower line in this way would join
246 true pairs and 2 pairs of
strangers, down from 13: a twin usually takes
the right partner first. Jaro's method settles all partners at once rather than one by
one. Real files hold duplicates within themselves, where this rule would be
wrong.

{{% lectures/code %}}

``` r
block <- a$village == b$village |
  substr(a$born, 1, 4) == substr(b$born, 1, 4)
c(pairs = sum(block), true = sum(block & truth))
```

    pairs  true 
     4517   254 

``` r
keep <- logical(length(score))
used_a <- used_b <- c()
for (k in order(-score)) {
  if (score[k] < lower) break
  if (!a$record[k] %in% used_a && !b$record[k] %in% used_b) {
    keep[k] <- TRUE
    used_a <- c(used_a, a$record[k])
    used_b <- c(used_b, b$record[k])
  }
}
c(true = sum(keep & truth), strangers = sum(keep & !truth))
```

         true strangers 
          246         2 

{{% /lectures/code %}}
{{% /lectures/deeper %}}

[^1]: Fellegi IP, Sunter AB (1969). A theory for record linkage. *Journal of
    the American Statistical Association*.
    <https://doi.org/10.1080/01621459.1969.10501049>

[^2]: Jaro MA (1995). Probabilistic linkage of large public health data
    files. *Statistics in Medicine*.
    <https://doi.org/10.1002/sim.4780140510>

[^3]: Harron K, Dibben C, Boyd J, Hjern A, Azimaee M, Barreto ML,
    Goldstein H (2017). Challenges in administrative data linkage for research.
    *Big Data & Society*. <https://doi.org/10.1177/2053951717745678>

[^4]: Gilbert R, Lafferty R, Hagger-Johnson G, Harron K, Zhang LC, Smith P,
    Dibben C, Goldstein H (2017). GUILD: GUidance for Information about Linking
    Data sets. *Journal of Public Health*.
    <https://doi.org/10.1093/pubmed/fdx037>

[^5]: HL7 International (2019). FHIR release 4: Patient, and the operation
    match. <https://hl7.org/fhir/R4/patient.html>,
    <https://hl7.org/fhir/R4/patient-operation-match.html>
