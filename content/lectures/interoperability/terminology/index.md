---
title: A Heart by Any Other Name
description: >-
  Six people write down one disease in six ways, and a search finds only one of
  them. A terminology puts one numbered concept behind all the words and links
  it to wider ones, which also shows how an obvious question can miss most of
  the patients it was meant for.
date: 2023-06-03T00:00:00.000Z
weight: 110
tags:
  - terminology
  - snomed-ct
  - interoperability
  - r
params:
  kind: lecture
---


The doctor drops a pile of ward notes on the desk. "How many of these are about
a heart attack? You have a computer."

Your job at our heart clinic is the numbers. Its folder holds 303 patients from
the Cleveland Clinic of the 1980s, published without names. One of them [fell ill in another
town](/lectures/interoperability/information/). His journey
is our story, and his row a real record.

A heart attack is the death of part of the heart muscle because its blood supply
is cut off. These notes are not from our 303. We wrote them ourselves, so that we
know the right answer.

Six people wrote them, and each has a habit. The ward doctor writes "heart
attack", the night nurse "MI", the specialist "myocardial infarction", which is
the same thing in Greek and Latin. The family doctor writes "cardiac infarction",
the ambulance crew "a coronary", and a student, fresh from a textbook,
"myocardial infarct".

## A search finds letters

The idea everybody has first is to search for the words. A search box compares
letters and has no notion of what a word is about.

{{% lectures/walkthrough id="1" %}}
How much does a search find?
<!--slot-->

1.  Of the 36 lines, 24 are about a heart attack.

2.  A search for "heart attack" returns the ward doctor's
    4 lines.

    4 / 24 = one in
    6

3.  A search for all six wordings returns 29 lines. Among them,
    3 are about a leaking heart valve and
    2 about the arteries.

    29 - 5 =
    24

{{% lectures/result %}}

One word finds 4 of 24. Six find them all
and bring 5 strangers along.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

The long list will not do. Tomorrow somebody writes "STEMI", short for a heart
attack with a raised "ST segment", a stretch of the heart tracing, and the list
is short again.
A careless search for the two letters "mi" returns 10 lines,
among them "Admitted" and "Family".

Two troubles are mixed here. One thing has many words, called **synonyms**. And
one word may mean several things. "MI" is also mitral insufficiency, a valve
inside the heart that fails to close. A "cold" may be a running nose or the
state of somebody's feet. A person reads the rest of the line and knows. A
search does not.

{{% lectures/code %}}

``` r
ways <- c("heart attack", "MI", "myocardial infarction",
          "cardiac infarction", "coronary", "myocardial infarct")
written <- c("a heart attack", "an MI", "a myocardial infarction",
             "a cardiac infarction", "a coronary",
             "a myocardial infarct")
frames <- c("Came in with %s.", "Had %s two years ago.",
            "Doing well after %s.", "Second visit since %s.")
attack <- as.vector(outer(frames, written, sprintf))
other <- c(
  "Echo shows mild MI, the valve leaks.",
  "MI is moderate, no change since June.",
  "Murmur of MI, listen again next visit.",
  "Coronary arteries narrowed on the film.",
  "Coronary arteries look normal.",
  "Has a cold, no fever.",
  "Hands and feet cold, blanket given.",
  "Admitted for observation overnight.",
  "Family asked about visiting hours.",
  "Pulse taken after ten minutes of rest.",
  "Chest wall tender after a fall.",
  "Cholesterol discussed, diet advice given."
)
notes <- data.frame(
  line = c(attack, other),
  attack = rep(c(TRUE, FALSE), c(length(attack), length(other)))
)
nrow(notes)
```

    [1] 36

``` r
sum(notes$attack)
```

    [1] 24

``` r
# Which lines hold this word, as a whole word?
holds <- function(word) {
  grepl(paste0("\\b", word, "\\b"), notes$line, ignore.case = TRUE)
}
one_word <- holds("heart attack")
sum(one_word & notes$attack)
```

    [1] 4

``` r
any_word <- Reduce(`|`, lapply(ways, holds))
c(found = sum(any_word),
  right = sum(any_word & notes$attack),
  wrong = sum(any_word & !notes$attack))
```

    found right wrong 
       29    24     5 

{{% /lectures/code %}}

## Put something in the middle

Your telephone has met this problem. You call one person "Dad" and the bank
writes to him by his surname. The telephone keeps one entry for him, with one
number, and the names hang from the entry.

We can do the same with diseases. The entry is a **concept**, one meaning kept
apart from every word for it. Each word or phrase for it is a **term**. The
concept gets a number, its **code**, which the computer stores and compares.

<figure id="fig-concept">
<img src="figures/fig-concept-1.svg" alt="A scheme. Six boxes on the left hold heart attack, a coronary, myocardial infarction, cardiac infarction, myocardial infarct and MI. All six point to one box on the right: heart muscle dies for lack of blood, number 22298006. MI also points to a second box: a heart valve that leaks, with its own number." loading="lazy">
<figcaption>Figure 1: Words on the left, meanings on the right. Six ways of writing lead to one concept with one number, and one of them also leads elsewhere.</figcaption>
</figure>

The number is bare on purpose. In [ICD-10](/lectures/interoperability/classification/),
the tenth International Classification of Diseases, the code of a sudden heart
attack begins I21, which tells you where its drawer stands. That is handy until
the thing has to move, or belongs in two places. A number that says nothing
about the disease need not change when our ideas do. Keep the writer's own words
beside it, in case the code was badly chosen.

The best known large collection of such concepts is **SNOMED CT**, the
Systematized Nomenclature of Medicine, Clinical Terms. It is a **terminology**,
made of concepts, their names and the links between them. In its international edition
of 1 July 2026, "heart attack", "cardiac infarction" and "myocardial infarct"
are all names of concept 22298006. "A coronary" is not.[^1] No list has
every nickname, so somebody, or some program, still has to tie the words to the
concept, ideally while the writer is there to say what was meant.

{{% lectures/deeper %}}
What is in the number
<!--slot-->

A SNOMED CT identifier is not wholly empty. It holds a running number for the
item, a short part that says what kind of thing it names (a concept, a name or
a link), a check digit that catches many typing errors, and for some content the
mark of the organisation that added it. None of this says anything about
the disease.

The tempting alternative is a number that shows the place: 1000 for a group,
1200 for a part of it, 1280 for a part of that. James Cimino, whose rules we
meet below, gave the reasons against it. With one digit for each level there
is room for only ten under any concept, and a concept that belongs in two places
would need two numbers.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(ggplot2)
words <- data.frame(
  y = 6:1,
  term = c("heart attack", "a coronary", "myocardial\ninfarction",
           "cardiac\ninfarction", "myocardial\ninfarct", "MI")
)
meaning <- data.frame(
  y = c(4.3, 0.9),
  text = c("heart muscle\ndies for lack\nof blood\n\n22298006",
           "a heart valve\nthat leaks\n\nanother number")
)
to <- data.frame(y = c(6:1, 1), yend = c(rep(4.3, 6), 1))
ggplot() +
  geom_segment(data = to, aes(x = 3.6, y = y, xend = 6, yend = yend),
               colour = "#8a4b00", linewidth = 0.5,
               arrow = arrow(length = unit(2.5, "mm"))) +
  geom_label(data = words, aes(1.9, y, label = term),
             lineheight = 0.9) +
  geom_label(data = meaning, aes(7.9, y, label = text),
             fill = "#e3f0f1", lineheight = 0.95,
             label.padding = unit(2.5, "mm")) +
  annotate("text", x = c(1.9, 7.9), y = 6.85, fontface = "bold",
           label = c("written", "meant")) +
  coord_cartesian(xlim = c(0.1, 10), ylim = c(-0.1, 7.1),
                  expand = FALSE) +
  theme(axis.text = element_blank(), axis.title = element_blank(),
        panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## A drawer cannot be in two places

"Now everybody with any heart disease," says the doctor, who does not want to
type the name of every heart disease there is.

Concepts are joined by a plain link called **is a**. Typical angina is an
angina. Angina is an ischaemic heart disease, one in which the heart muscle gets
too little blood, and that is a heart disease. Read the links upwards and every
concept finds its wider families.

Angina, the chest pain of a heart short of blood, belongs to two families. It is
a heart disease and it is a chest pain. In a chest of drawers you would have to choose,
since a folder lies in one drawer. SNOMED CT lets a concept hang from several
wider ones, called its parents. Such a web is a **polyhierarchy**.[^2]

<figure id="fig-tree">
<img src="figures/fig-tree-1.svg" alt="A tree of eleven concepts. Heart disease is at the top, with disorder of coronary artery and ischemic heart disease below it. Chest pain stands apart to the right. Coronary arteriosclerosis is under disorder of coronary artery. Myocardial infarction is under ischemic heart disease. Angina pectoris is under both ischemic heart disease and chest pain. Acute and old myocardial infarction are under myocardial infarction, typical and atypical angina under angina pectoris." loading="lazy">
<figcaption>Figure 2: Each line reads upwards as “is a”. Angina pectoris hangs from two parents. These are only the concepts on our short list, with the steps between them left out, under SNOMED CT’s own American spellings.</figcaption>
</figure>

Now a computer can do the fetching. Start at one concept in <a href="#fig-tree" class="quarto-xref">Figure 2</a>, collect
what hangs below it, then what hangs below that, until nothing is left.

{{% lectures/walkthrough id="2" %}}
How many kinds of heart disease can one question reach?
<!--slot-->

We use our whole list, which holds a few more concepts than the drawing.

1.  Directly under heart disease are ischaemic heart disease, disorder of
    coronary artery, heart failure and a thickened left ventricle: 4.

2.  Directly under those there are 3 more.

3.  Further down come 6, and at the bottom 1.

4.  Add them up.

    4 + 3 + 6 + 1 =
    14

{{% lectures/result %}}

One question about heart disease reaches
14 narrower concepts on our list.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

Nobody typed their names. A new kind of heart attack, added under heart attack
next year, is found by the same question.

{{% lectures/deeper %}}
Asking a terminology server
<!--slot-->

A program that holds a terminology and answers questions about it is called a
terminology server. SNOMED International has a small language for such
questions, the Expression Constraint Language, at version 2.3. In it,
`<< 414545008` means "ischaemic heart disease and everything below it", and `OR`
joins two such sets:

`<< 414545008 OR << 414024009`

Our `descendants` function does the same on a toy scale. It follows only "is a".
SNOMED CT has other links too, such as where in the body a disorder is, and the
same language can ask about those. By default the answer holds current concepts.
Retired ones need to be asked for, with what the language calls a history
supplement.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
terms <- read.csv("../files/terms.csv", colClasses = "character")
sct <- terms[terms$system == "snomed", ]

# The concepts on our list that sit directly under a code.
children <- function(code) {
  parents <- strsplit(sct$parent, " ")
  sct$code[vapply(parents, function(p) code %in% p, TRUE)]
}

# Everything below it: the children, their children, and so on.
descendants <- function(code) {
  kids <- children(code)
  unique(c(kids, unlist(lapply(kids, descendants))))
}
```

``` r
# Where each concept stands in the drawing.
place <- data.frame(
  code = c("56265001", "414024009", "414545008", "29857009",
           "53741008", "22298006", "194828000",
           "57054005", "1755008", "429559004", "371807002"),
  x = c(1.75, 1, 2.5, 4,  1, 2.2, 3.5,  1, 2, 3, 4),
  y = c(4,    3, 3,   3,  2, 2,   2,    1, 1, 1, 1)
)
# The official name, broken into short lines.
name <- sct$display[match(place$code, sct$code)]
name <- vapply(name, function(n) {
  paste(strwrap(n, 13), collapse = "\n")
}, "")
place$label <- sub("arteriosclerosis", "arterio-\nsclerosis", name)

# One line for each "is a" between two drawn concepts.
links <- do.call(rbind, lapply(place$code, function(p) {
  k <- intersect(children(p), place$code)
  if (length(k) > 0) data.frame(parent = p, child = k)
}))
from <- place[match(links$parent, place$code), ]
to <- place[match(links$child, place$code), ]
links <- data.frame(x = from$x, y = from$y - 0.34,
                    xend = to$x, yend = to$y + 0.34)

# kind: how each box is painted.
draw_tree <- function(kind = rep("plain", nrow(place))) {
  d <- cbind(place, kind = kind)
  ggplot(d) +
    geom_segment(data = links, colour = "#484d54",
                 aes(x, y, xend = xend, yend = yend)) +
    geom_rect(aes(xmin = x - 0.48, xmax = x + 0.48,
                  ymin = y - 0.34, ymax = y + 0.34,
                  fill = kind, colour = kind, linetype = kind),
              linewidth = 0.8) +
    geom_text(aes(x, y, label = label), lineheight = 0.9,
              colour = ifelse(d$kind == "found", "white", "#161c26")) +
    scale_fill_manual(values = c(plain = "white", found = "#0f7981",
                                 missed = "#fbeedd")) +
    scale_colour_manual(values = c(plain = "#484d54",
                                   found = "#0f7981",
                                   missed = "#8a4b00")) +
    scale_linetype_manual(values = c(plain = "solid", found = "solid",
                                     missed = "22")) +
    coord_cartesian(xlim = c(0.5, 4.5), ylim = c(0.62, 4.38),
                    expand = FALSE) +
    theme(legend.position = "none", axis.text = element_blank(),
          axis.title = element_blank(),
          panel.grid.major = element_blank(),
          plot.margin = margin(2, 2, 2, 2))
}
```

``` r
draw_tree()
```

``` r
heart_disease <- "56265001"
step1 <- children(heart_disease)
step2 <- unique(unlist(lapply(step1, children)))
step3 <- unique(unlist(lapply(step2, children)))
step4 <- unique(unlist(lapply(step3, children)))
lengths(list(step1, step2, step3, step4))
```

    [1] 4 3 6 1

``` r
length(descendants(heart_disease))
```

    [1] 14

{{% /lectures/code %}}

## The obvious question misses

"Good," says the doctor. "Now all our patients with ischaemic heart disease."

We give the 303 real patients codes, as other chapters of this course do. Each
gets a code for their kind of chest pain, or for having none. Those in whom the
study found a heart vessel narrowed by more than half also get **coronary
arteriosclerosis**, the hardening and narrowing of the heart's own arteries.
That fit is only rough, since the study had its own definition. (Our copy of the
file records the diagnosis backwards, and we
[put it right](/lectures/biostatistics/independence/) first.)[^3] Then we
ask.

{{% lectures/walkthrough id="3" %}}
How many patients with a narrowed vessel does it find?
<!--slot-->

1.  Coronary arteriosclerosis is coded for 138 patients.

2.  That code sits under disorder of coronary artery, not under ischaemic heart
    disease. The question never picks it up.

3.  Some of them also carry a code for typical or atypical angina, which the
    question does pick up. By that side door come 16.

4.  The rest stay outside.

    138 - 16 =
    122

{{% lectures/result %}}

The question misses 122 of the
138 patients, or 88%.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

No warning appeared. The computer answered what it was asked, with a tidy list
of 73 patients.

<figure id="fig-catch">
<img src="figures/fig-catch-1.svg" alt="The same tree. Ischemic heart disease and everything below it are dark: myocardial infarction, angina pectoris, acute and old infarction, typical and atypical angina. Disorder of coronary artery and coronary arteriosclerosis have dashed borders and are not caught." loading="lazy">
<figcaption>Figure 3: The question catches the dark boxes. The dashed boxes, a coronary artery branch, stay outside it, although a doctor would probably count them.</figcaption>
</figure>
{{% lectures/keynumber %}}
122 of 138
<!--slot-->

patients with a narrowed heart vessel are missed by the obvious question,
although each has a code saying so.

{{% /lectures/keynumber %}}

People part over whether SNOMED CT is wrong here. A shortage of blood
happens to the muscle. A narrowing happens to the pipe, and may or may not starve the
muscle. SNOMED CT does not put the narrowing under ischaemic heart disease. The
classification ICD-10 does: its ischaemic heart diseases include atherosclerotic
heart disease and coronary artery disease.[^4] The two lists draw the line in
different places, and nothing on the screen told the doctor.

The list of 73 is odd the other way too.
57 of those patients had no vessel narrowed by more
than half. The patient who travelled, first in our folder, is one. He is there
because his chest pain was recorded as typical angina. Our file cannot say
whose heart muscle was short of blood. It holds the pain as described and the
arteries as seen.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
# the label is reversed, see chapter 5
heart$disease <- heart$target == 0

# Codes for chest pain, in the order of the file's 0, 1, 2, 3.
pain <- c("84387000", "371807002", "29857009", "429559004")
record <- lapply(seq_len(nrow(heart)), function(i) {
  c(pain[heart$cp[i] + 1], if (heart$disease[i]) "53741008")
})
sum(heart$disease)
```

    [1] 138

``` r
# Whom does a question find? Any of their codes may answer it.
wanted <- function(top) c(top, unlist(lapply(top, descendants)))
ask <- function(top) {
  vapply(record, function(mine) any(mine %in% wanted(top)), TRUE)
}
one <- ask("414545008") # ischaemic heart disease and below
c(found = sum(one),
  narrowed_found = sum(one & heart$disease),
  narrowed_missed = sum(!one & heart$disease))
```

              found  narrowed_found narrowed_missed 
                 73              16             122 

``` r
kind <- ifelse(place$code %in% wanted("414545008"), "found", "plain")
kind[place$code %in% wanted("414024009")] <- "missed"
draw_tree(kind)
```

{{% /lectures/code %}}

## Test the question on cases you know

The count gives no hint of this. A laboratory tries a new machine on samples
with known answers, and we do the same with a few invented cases.

{{% lectures/table %}}
<div class="table-scroll">

| Invented case            | Wanted | One branch | Both |
|:-------------------------|:-------|:-----------|:-----|
| Old heart attack         | yes    | yes        | yes  |
| Narrowed coronary artery | yes    | no         | yes  |
| Typical angina           | yes    | yes        | yes  |
| Heart failure            | no     | no         | no   |
| Non-heart chest pain     | no     | no         | no   |

</div>
<!--slot-->
The case that fails shows which branch is missing.
{{% /lectures/table %}}

The narrowed artery should come and does not. So we ask for two branches,
ischaemic heart disease and disorder of coronary artery.

{{% lectures/table %}}
<div class="table-scroll">

| Asked for    | Found | Narrowed | Not narrowed |
|:-------------|------:|---------:|-------------:|
| One branch   |    73 |       16 |           57 |
| Two branches |   195 |      138 |           57 |

</div>
<!--slot-->
Patients found, and whether the study saw a vessel narrowed by more than half.
{{% /lectures/table %}}

Now all 138 are there. So are
57 whose only ticket is the pain they described.
Whether that is enough is for the doctor to decide, and to write down beside the
count. In the full terminology, disorder of coronary artery also holds things
such as a bulge in the artery wall, so read what a wide branch brings home.

{{% lectures/takeaway %}}

The question about ischaemic heart disease missed 122
of 138 patients with a narrowed vessel, and only cases with
known answers would have shown it.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
cases <- data.frame(
  case = c("Old heart attack", "Narrowed coronary artery",
           "Typical angina", "Heart failure", "Non-heart chest pain"),
  code = c("1755008", "53741008", "429559004",
           "84114007", "274668005"),
  wanted = c(TRUE, TRUE, TRUE, FALSE, FALSE)
)
cases$one <- cases$code %in% wanted("414545008")
cases$two <- cases$code %in% wanted(c("414545008", "414024009"))
cases[, c("case", "wanted", "one", "two")]
```

                          case wanted   one   two
    1         Old heart attack   TRUE  TRUE  TRUE
    2 Narrowed coronary artery   TRUE FALSE  TRUE
    3           Typical angina   TRUE  TRUE  TRUE
    4            Heart failure  FALSE FALSE FALSE
    5     Non-heart chest pain  FALSE FALSE FALSE

``` r
two <- ask(c("414545008", "414024009"))
counts <- rbind(one = c(sum(one), sum(one & heart$disease),
                        sum(one & !heart$disease)),
                two = c(sum(two), sum(two & heart$disease),
                        sum(two & !heart$disease)))
colnames(counts) <- c("found", "narrowed", "not_narrowed")
counts
```

        found narrowed not_narrowed
    one    73       16           57
    two   195      138           57

{{% /lectures/code %}}

## What makes a list last

In 1998 James Cimino set out what a medical vocabulary should do if it is to
serve many purposes for many years.[^5] Each wish is easier to see with a
drawer that breaks it.

{{% lectures/table %}}
<div class="table-scroll">

| Wish | A drawer that breaks it |
|:-----------------------------------|:-----------------------------------|
| One concept, one meaning | A drawer labelled "MI": muscle or valve? |
| A meaning never changes | An old label given to a new disease |
| The number says nothing | Numbering with room for only ten |
| More than one parent | Angina filed under heart, lost to chest pain |
| Fine and coarse detail | Only "diabetes", when the kind matters |
| No "not elsewhere classified" | Contents that change when a drawer is added |

</div>
<!--slot-->
Six of Cimino's wishes.
{{% /lectures/table %}}

The last one surprises people fresh from drawers. A counting list needs a
drawer for "the rest". A list for recording is better without it, because "the
rest" changes its meaning every time the list grows.

The second protects old records. SNOMED CT does not delete a concept it stops
using. It marks it **inactive**: old records may still hold it, new ones should
not.

{{% lectures/deeper %}}
Codes put together
<!--slot-->

No list can hold every combination of disease, side, severity and site. So there
are two ways to say a detailed thing. In the first, the combination already has
a concept of its own. Our list has one: "FH: Myocardial infarction", where FH
is family history, all in one code. It is not the patient's own heart
attack, which is the trouble of a
[later chapter](/lectures/interoperability/context/).

In the second, the writer builds the meaning from parts when recording it: a
fracture of bone, refined by where it is, the thigh bone. SNOMED CT calls this
**postcoordination** and has a written form for it. It saves making a
concept for every combination. The price is that software must recognise that
the built version and a ready-made one, if it appears later, say the same thing.

{{% /lectures/deeper %}}

## One list to record, another to count

SNOMED CT does not replace the drawers of ICD-10, because the two do different
jobs. At the bedside one wants to say exactly what is there, and to find it again by
any of its families. For counting deaths or bills, each case must be in exactly
one drawer, so that totals add up. So we record with the terminology and, for
counts, carry the codes over to the classification. That is called
[mapping](/lectures/interoperability/mapping/).

The fine list has its price. It is large, and two careful people may pick
different concepts for the same sentence. It also needs a licence. SNOMED
International does not charge for using the international edition in its member
countries, so check whether yours is one.

{{% lectures/deeper %}}
What the review could and could not say
<!--slot-->

A paper called "Clinical terminology: why is it so hard?" argued that
software for patient care demands far more of a terminology than statistics and
billing ever did.[^6] A review of 17 studies of SNOMED CT in electronic
records found that the commonest aim was to make it the common standard, with
benefits reported mostly in data quality and in finding and adding up records.
Its authors wanted better evidence that patients are the better for
it.[^7]

The review covered studies published from 2017 to 2022 that described a use of
SNOMED CT in an electronic record. It left out studies that only used
the codes to assemble research data. Of the 17, only 5 were put down as in
daily use; others were still being built or brought in. The records
themselves were often poorly described. So the review tells us what people have
tried SNOMED CT for, more than how well it worked.

{{% /lectures/deeper %}}

## Beside the count

In the record we let a clinician pick a concept by any of its names and keep
what they typed. To count, we ask for a branch instead of a list of words, note
the branches and the edition, and try the question on known cases.

The doctor takes a pen and writes beside the number, "195 patients coded
with ischaemic heart disease or a disorder of a coronary artery, or anything
below either; 57 of them on the kind of pain alone.
SNOMED CT, International Edition of 1 July 2026."

[^1]: SNOMED CT concepts, codes and terms are copyright SNOMED
    International and quoted here unchanged, from the International Edition of 1
    July 2026, read through <https://tx.fhir.org> in December 2026. Using them in
    a system needs a licence, free in member countries.
    <https://www.snomed.org/>

[^2]: SNOMED International. *SNOMED CT Starter Guide* (also the source for
    licence fees), its glossary, and the *Expression Constraint Language*
    specification, version 2.3.
    <https://docs.snomed.org/>, read in December 2026.

[^3]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).

[^4]: World Health Organization. *ICD-10*, version of 2019, block I20 to I25,
    category I25.1. <https://icd.who.int/browse10/2019/en>

[^5]: Cimino JJ (1998). Desiderata for controlled medical vocabularies in
    the twenty-first century. *Methods of Information in Medicine*.
    <https://doi.org/10.1055/s-0038-1634558>

[^6]: Rector AL (1999). Clinical terminology: why is it so hard? *Methods
    of Information in Medicine*. <https://doi.org/10.1055/s-0038-1634418>

[^7]: Vuokko R, Vakkuri A, Palojoki S (2023). Systematized Nomenclature of
    Medicine-Clinical Terminology (SNOMED CT) clinical use cases in the context
    of electronic health record systems: systematic literature review. *JMIR
    Medical Informatics*. <https://doi.org/10.2196/43750>
