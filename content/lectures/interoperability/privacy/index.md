---
title: Nobody's Name Is in It
description: >-
  A researcher asks for a file about every adult of a district, and there is not
  one name in it. We find the doctor's neighbour in it with three questions,
  then try to hide her and see what that costs.
date: 2023-10-07T00:00:00.000Z
weight: 200
tags:
  - privacy
  - anonymisation
  - r
  - interoperability
params:
  kind: lecture
---


"Send it," says the doctor. "There is not a single name in it." A researcher has
asked for the district's survey of blood pressure, one row for each of
20,399 adults, and the request has landed on your desk at the
heart clinic ([where the course begins](/lectures/interoperability/information/)).

The district is an invented one, with everyone in it made up by a computer. So we
may go looking for somebody in the file and nobody can be hurt. Never try this on
real data about real people.

## Three questions about the neighbour

The records officer, keeper of the clinic's files, wants to try something
first. "Think of your own neighbour," the officer says to the doctor. "Which
village? We have them by number."

"Eleven."

"A man or a woman? How old?"

"A woman. Sixty."

The records officer types the three answers. One row comes back.

{{% lectures/table %}}
<div class="table-scroll">

| Also in her row      | The file says |
|:---------------------|:--------------|
| Household wealth     | Poorest fifth |
| Smokes               | No            |
| Blood pressure       | 161/92 mm Hg  |
| Ever told it is high | No            |

</div>
<!--slot-->
Three facts went in, and the rest of a simulated person came out.
{{% /lectures/table %}}

The neighbour's blood pressure is high, and according to the file nobody has ever
told her so. The doctor now knows something that she may not, and nobody asked her
whether the doctor could. The records officer closes the file. "I had no business
reading that, and neither had you."

A village, a sex and an age are not secrets, since you learn them over a garden
wall. Facts that are harmless one at a time and point to one person together are
called **quasi-identifiers**, which means something close to names. The doctor
suggests that the neighbour was simply unlucky.

{{% lectures/code %}}

``` r
district <- read.csv("../../data/district.csv") # simulated
found <- subset(district,
  village == 11 & sex == "female" & age == 60)
nrow(found)
```

    [1] 1

``` r
found[, c("wealth", "smoker", "sbp", "dbp", "told")]
```

         wealth smoker sbp dbp told
    2549      1      0 161  92    0

{{% /lectures/code %}}

## Few facts are enough

Picture a wall of pigeonholes, one for every possible combination of facts, with
each person dropped into the one that fits. Whoever has a hole alone can be
picked out.

With the village alone there are 96 holes. With village, sex and
year of age there are
13,440. Add five levels of
wealth, and smoking or not, and there are
134,400, many more than
there are people. Each new fact multiplies the holes, and the people stay the
same.

<figure id="fig-alone">
<img src="figures/fig-alone-1.svg" alt="Five horizontal bars. Village alone: 0 percent. Village and sex: 0 percent. With age: 17%. With wealth: 58%. With smoking: 66%." loading="lazy">
<figcaption>Figure 1: Share of the 20,399 simulated adults who are the only one with their facts, as facts are added.</figcaption>
</figure>

In <a href="#fig-alone" class="quarto-xref">Figure 1</a> nothing happens until age arrives. Then wealth and smoking carry
it much further.

{{% lectures/keynumber %}}
66%
<!--slot-->

of the 20,399 adults are the only one in the district with their
village, sex, age, wealth and smoking habit.

{{% /lectures/keynumber %}}

In a small place, being one of a kind is ordinary. The neighbour's village shows
how it happens.

{{% lectures/walkthrough id="1" %}}
How many people in the neighbour's village are alone?
<!--slot-->

1.  Count the holes. From 18 to 82 there are
    65 ages, for two sexes.

    65 × 2 = 130

2.  Drop in the village's 146 adults. They fill
    82 holes.

3.  Count the holes that hold exactly one person: 38.

4.  Share these among all the adults of the village.

    38 / 146 =
    26 in 100

{{% lectures/result %}}

In village 11, 26% of adults can be picked out by sex and
age. The neighbour is one of them.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
home <- subset(district, village == 11)
range(home$age)
```

    [1] 18 82

``` r
who <- paste(home$sex, home$age)
c(adults = nrow(home), holes_used = length(unique(who)),
  alone = sum(alone(who)))
```

        adults holes_used      alone 
           146         82         38 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

What an outsider knows differs, since a shopkeeper knows who smokes and an
employer knows dates of birth. Our folder of heart patients gives itself away too
([Who Answers for It?](/lectures/artificial-intelligence/practice/)).

{{% lectures/code %}}

``` r
alone <- function(x) !(x %in% x[duplicated(x)])
combine <- function(...) paste(...)
with(district, {
  three <- combine(village, sex, age)
  five <- combine(village, sex, age, wealth, smoker)
  c(three_facts = mean(alone(three)),
    five_facts = mean(alone(five)))
})
```

    three_facts  five_facts 
      0.1673611   0.6600324 

``` r
library(ggplot2)
columns <- c("village", "sex", "age", "wealth", "smoker")
shares <- sapply(1:5, function(n) {
  mean(alone(do.call(paste, district[columns[1:n]])))
})
facts <- c("Village", "+ sex", "+ age", "+ wealth", "+ smoking")
added <- data.frame(facts = factor(facts, rev(facts)), shares)
added$label <- paste0(round(100 * shares), "%")
ggplot(added, aes(shares, facts)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = label), hjust = -0.2) +
  scale_x_continuous(limits = c(0, 0.8),
                     labels = function(x) paste0(100 * x, "%")) +
  labs(x = "Alone with these facts", y = NULL)
```

{{% lectures/then %}}
How many people in the neighbour's village are alone?
{{% /lectures/then %}}
{{% /lectures/code %}}

## A number instead of a name

"Then we split it," says the doctor. "Village, sex, age and blood pressure go in
one file. Wealth and smoking go in another. In place of a name, each person gets
a number drawn by lot."

The second file looks safe, because it can hold only ten kinds of row.

Even the rarest kind is shared by
1,288 people. But the neighbour's
three facts still pick out one row in the first file, with the number
10656. Look up that number in the second file, and there are her wealth
and her smoking again.

A number or code that stands in for a name is a **pseudonym**. It works like a
mask, in that whoever wears it is recognisably the same person every time.
Somebody also usually keeps the list that leads back to names. Such data are
**pseudonymous**, which is a different thing from **anonymous**, where nobody can
be picked out any more.

The tie that lets the curious follow the neighbour from file to file also lets
the honest follow a patient over years
([Is This the Same Person?](/lectures/interoperability/identity/)). It is worth
having and has to be guarded. Where the law draws the line differs between
countries, so ask.

{{% lectures/deeper %}}
Why not scramble the identity number?
<!--slot-->

A tempting idea is to replace each identity number by its **hash**, a
fingerprint computed from it. The same number always gives the same fingerprint,
and the fingerprint looks like nonsense.

Nonsense to look at, but anybody who knows the recipe can compute it. Identity
numbers follow a pattern, and there are not endlessly many of them. An outsider
can fingerprint every possible number and compare the results with the file. The
fingerprint hides a secret only if the thing fingerprinted was hard to guess.

Two better ways are a number drawn by lot, with the list kept by somebody who
does not get the data, and a fingerprint that also needs a secret key. Both move
the problem to a thing that can be locked up. Neither makes the other facts in the
row disappear.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
set.seed(5)
number <- sample(nrow(district)) # a number drawn by lot
pressure <- data.frame(number,
  district[, c("village", "sex", "age", "sbp", "dbp")])
habits <- data.frame(number, district[, c("wealth", "smoker")])
min(table(habits$wealth, habits$smoker))
```

    [1] 1288

``` r
hers <- subset(pressure,
  village == 11 & sex == "female" & age == 60)$number
subset(habits, number == hers)
```

         number wealth smoker
    2549  10656      1      0

{{% /lectures/code %}}

## Hide in a crowd

"So make sure nobody is alone," says the doctor.

A witness who remembers a tall bearded man is no help if the police line up five
of them. We can do the same for a row by making facts vaguer, so that sixty
becomes "58 to 62" and a village becomes its health centre, which serves a dozen
villages.

A file is **k-anonymous** when everybody shares their quasi-identifiers with at
least k − 1 others.[^1] We take k to be 5, a number we chose ourselves,
and count the people still in smaller groups.

{{% lectures/table %}}
<div class="table-scroll">

| Ages          | Place         | In groups under 5 |
|:--------------|:--------------|------------------:|
| Exact         | Village       |            16,394 |
| 5-year bands  | Village       |             1,730 |
| 10-year bands | Village       |               578 |
| 20-year bands | Village       |               330 |
| Exact         | Health centre |               418 |
| 5-year bands  | Health centre |                 0 |

</div>
<!--slot-->
People still in a group of fewer than 5, as facts blur.
{{% /lectures/table %}}

Even twenty-year bands leave 330 people behind, all 78 or
older, too few in one village to hide among one another. Five-year bands with
health centres bring the count to zero. The neighbour's three facts now fit
92
rows, one for every woman of 58 to 62 at her health centre.

That has a price. Take the upper number of the blood pressure, and ask how it
rises with age.

<figure id="fig-cost">
<img src="figures/fig-cost-1.svg" alt="Mean upper blood pressure rises steadily from about 116 mm Hg at age 18 to about 155 at age 87. Short lines for 5-year bands lie on the dots. Long flat lines for 20-year bands cut across them and jump at ages 38, 58 and 78." loading="lazy">
<figcaption>Figure 2: Upper blood pressure by age in the simulated district. Bands of 5 years follow each year of age (dots) closely; bands of 20 years make steps.</figcaption>
</figure>

Five-year bands lose little. Twenty-year bands make 38 and 57 look alike,
although their average pressures differ by
9 mm Hg.

The larger loss is place. High blood pressure here means measured at 140/90 or
above, or ever told, or under treatment.

Among villages, the share of adults with high blood pressure runs from
13% to 56%. Among health centres it
runs only from 29% to 38%. The
district's health officer had hoped to learn which village to visit first. That village has
dissolved into its neighbours.

We could instead keep the villages and delete the rows left in small groups.

With twenty-year bands that removes 330 rows, and they are far
from random, since 86% of these oldest people
have high blood pressure, against 33% of all adults.
Every detail we keep is of use to the researcher and also helps somebody to find
the neighbour.

{{% lectures/takeaway %}}

Putting everybody in a group of at least 5 took health centres and five-year age
bands, and the range of high blood pressure between places shrank from
13% to 56% among villages to
29% to 38% among centres.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
district$centre <- villages$centre[district$village]
small <- function(years, place) {
  band <- (district$age - 18) %/% years
  group <- paste(district[[place]], district$sex, band)
  size <- ave(seq_along(group), group, FUN = length)
  sum(size < 5)
}
steps <- data.frame(
  years = c(1, 5, 10, 20, 1, 5),
  place = rep(c("village", "centre"), c(4, 2)))
steps$under_5 <- mapply(small, steps$years, steps$place)
steps
```

      years   place under_5
    1     1 village   16394
    2     5 village    1730
    3    10 village     578
    4    20 village     330
    5     1  centre     418
    6     5  centre       0

``` r
by_age <- aggregate(sbp ~ age, data = district, FUN = mean)
band_means <- function(years, label) {
  from <- 18 + years * ((by_age$age - 18) %/% years)
  mid <- tapply(district$sbp,
    18 + years * ((district$age - 18) %/% years), mean)
  start <- as.numeric(names(mid))
  data.frame(from = start,
             to = pmin(start + years, max(district$age) + 1),
             sbp = as.vector(mid), bands = label)
}
bands <- rbind(band_means(5, "5-year bands"),
               band_means(20, "20-year bands"))
bands$bands <- factor(bands$bands, unique(bands$bands))
ggplot(by_age, aes(age, sbp)) +
  geom_point(colour = "#484d54", size = 1.2) +
  geom_segment(data = bands,
    aes(x = from - 0.5, xend = to - 0.5, yend = sbp,
        colour = bands, linetype = bands), linewidth = 1) +
  scale_colour_manual(values = c("#0f7981", "#8a4b00")) +
  labs(x = "Age (years)", y = "Upper pressure (mm Hg)",
       colour = NULL, linetype = NULL)
```

``` r
district$high <- with(district,
  sbp >= 140 | dbp >= 90 | told == 1 | treated == 1)
by_village <- tapply(district$high, district$village, mean)
by_centre <- tapply(district$high, district$centre, mean)
range(by_village)
```

    [1] 0.1348837 0.5610561

``` r
range(by_centre)
```

    [1] 0.2914046 0.3828174

``` r
band <- paste(district$village, district$sex,
              (district$age - 18) %/% 20)
left_out <- ave(seq_along(band), band, FUN = length) < 5
c(rows = sum(left_out), youngest = min(district$age[left_out]))
```

        rows youngest 
         330       78 

``` r
mean(district$high[left_out])
```

    [1] 0.8636364

``` r
mean(district$high)
```

    [1] 0.3283985

{{% /lectures/code %}}

## The whole crowd has the same secret

A file with nobody in a small group sounds safe. But if all five bearded men are
known to have been to prison, the witness does not need to choose.

In the file that passed, all 14 women aged 78 to
82 at health centre 6 have high blood
pressure. Anybody who knows such a woman there now knows that about her, without
finding her row. The file holds 3 groups like this, with
32 people in them.

Almost the same secret tells almost as much. Among the 92 women in the
neighbour's group, 90 do not smoke. The records
officer cannot find her row and can still be fairly sure of that.

So what the members of a crowd have in common matters as much as its size. One
remedy asks for variety in the sensitive fact inside every group, and is
called **l-diversity**.[^2] It means blurring or deleting still more.

{{% lectures/deeper %}}
Two safe files can make an unsafe pair
<!--slot-->

Suppose we send the health officer a file with villages and wide age bands, and
send the researcher the same rows with health centres and narrow ones. Each file
alone may be 5-anonymous. If some other column, such as the two pressure
readings, lets the rows of one be matched with the rows of the other, the
recipient has village *and* narrow age band, a combination that neither file was
meant to give away.

The paper that defined k-anonymity describes this, and a second trap over time:
a file sent this year and again next year, with people added, can be compared
with itself. So keep a record of what has already left, and treat each
new release as if the old ones were on the same desk.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
line <- paste(district$centre, district$sex,
              (district$age - 18) %/% 5)
size <- ave(seq_along(line), line, FUN = length)
share <- ave(as.numeric(district$high), line, FUN = mean)
same <- size >= 5 & share == 1
sum(same)
```

    [1] 32

``` r
table(line[same])
```

    2 female 12   3 male 13 6 female 12 
              9           9          14 

{{% /lectures/code %}}

## It has happened

The paper on k-anonymity opens in Massachusetts. The insurer of state employees
gave researchers a file believed to be anonymous. For twenty dollars the author bought a city's voter list, with
names, postal codes, birth dates and sex. Six people in it had the state
governor's birth date, three of them were men, and only one lived in his postal
area. That was enough to pick out his medical records.

The facts need not be about body or address. A company released film ratings by
500,000 subscribers, names removed. Two researchers reported that eight ratings
and rough dates, even with two ratings wrong, would single out a record in 99%
of cases.[^3] With ratings posted in public on a film website, they found
the records of known users, including what looked like their political
leanings.

Our file holds every adult. Most files hold only some people, and being one of a
kind there does not mean being one of a kind outside.

{{% lectures/walkthrough id="2" %}}
Alone in a sample, but alone in the district?
<!--slot-->

1.  Draw one adult in ten by lot, 2,040 rows. That is the file
    the researcher gets.

2.  By village, sex and age, the number alone in this file is
    1,686.

3.  Of these, only 328 are alone in the
    whole district as well.

4.  Divide.

    328 / 1,686 =
    19 in 100

{{% lectures/result %}}

Only 19% of those who look unique in the sample
are unique in the district. The others have a double who was not drawn.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
three <- paste(district$village, district$sex, district$age)
set.seed(1) # the same draw every time
drawn <- sample(nrow(district), 2040)
in_sample <- alone(three[drawn])
in_district <- alone(three)[drawn]
c(alone_in_sample = sum(in_sample),
  alone_in_district_too = sum(in_sample & in_district))
```

          alone_in_sample alone_in_district_too 
                     1686                   328 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

That doubt protects less than one might hope. Rocher and colleagues built a model
that learns from a sample how likely a match is to be right.[^4] For the
governor's three facts it put the chance at 77 in 100. Using the model, they
estimated that 99.98% of Americans would be correctly re-identified in any
dataset holding 15 demographic facts about them. The figure is a model's estimate, and nobody counted people who had been
found.[^5]

## Before the file leaves

The experts do not agree here. Some argue that nobody can be sure of a match in
a partial file, and that open files let others check research. Rocher and
colleagues argue that removing names and then forgetting about the file no longer
protects people. On either view the risk can be made smaller.

- **Send only what the question needs.** For blood pressure by age and sex,
  three columns do. Every pair of sex and age is shared by at least
  11 adults, and the village is not
  there to blur.
- **Let the question travel.** You run the researcher's calculation and send back
  counts, with the small ones hidden
  ([Four Hospitals, One Question](/lectures/interoperability/common-model/),
  [The District on One Page](/lectures/community-epidemiology/report/)).
- **Add noise on purpose.** **Differential privacy** adds random amounts to
  published answers, sized so that any answer is almost as likely with as without
  one person's row.[^6]
- **Control the reader.** Named people, a purpose, an end date, a promise to look
  nobody up. Better, a locked room where only results come out.
- **Tell people** what their records are used for.

Rules differ between countries. Ask whoever answers for data protection where you
work before you copy the file.

{{% lectures/deeper %}}
Noise, on one count
<!--slot-->

How many adults of village 11 smoke? Publish the true number with a random amount
added, drawn so that small errors are common and large ones rare.

Five possible published values for a true count of 52. Adding or
removing one person changes a count by 1, and noise of this size is large enough
to blur that step while the count stays useful. A smaller step would matter less,
and a sum of incomes, where one person can change the answer a lot, would need
far more noise.

The loss of privacy adds up over questions, since many noisy answers to the same
question average out to the truth. So the questions have to be limited. Done
properly this is mathematics with a stated guarantee, and it is worth using a
tested tool and not these few lines.

{{% lectures/code %}}

``` r
smokers <- sum(district$village == 11 & district$smoker == 1)
set.seed(4)
noise <- rexp(5) - rexp(5) # Laplace noise of scale 1
c(true = smokers)
```

    true 
      52 

``` r
round(smokers + noise)
```

    [1] 51 56 53 52 52

{{% /lectures/code %}}
{{% /lectures/deeper %}}

The records officer offers the researcher three columns by tomorrow and a locked
room for anything more. The doctor, who would have sent the whole file this
morning, is not thrilled.

Our file had no names in it and was still not anonymous. That depends on what is
in a file and on what others already know, and no sender knows all of that.
The three columns go tomorrow, and nobody opens the neighbour's row again.

[^1]: Sweeney L (2002). k-anonymity: a model for protecting privacy.
    *International Journal of Uncertainty, Fuzziness and Knowledge-Based
    Systems*. <https://doi.org/10.1142/S0218488502001648>

[^2]: Machanavajjhala A, Kifer D, Gehrke J, Venkitasubramaniam M (2007).
    l-diversity: privacy beyond k-anonymity. *ACM Transactions on Knowledge
    Discovery from Data*. <https://doi.org/10.1145/1217299.1217302>

[^3]: Narayanan A, Shmatikov V (2008). Robust de-anonymization of large
    sparse datasets. *IEEE Symposium on Security and Privacy*.
    <https://doi.org/10.1109/SP.2008.33>

[^4]: Rocher L, Hendrickx JM, de Montjoye YA (2019). Estimating the success
    of re-identifications in incomplete datasets using generative models.
    *Nature Communications*. <https://doi.org/10.1038/s41467-019-10933-3>

[^5]: The summary of the paper speaks of Americans. Its text states the same
    figure for people in Massachusetts, the state whose census sample the
    estimate was made from.

[^6]: Dwork C, McSherry F, Nissim K, Smith A (2017). Calibrating noise to
    sensitivity in private data analysis. *Journal of Privacy and
    Confidentiality*. <https://doi.org/10.29012/jpc.v7i3.405> (first presented in
    2006).
