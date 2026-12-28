---
title: Not Her, Her Mother
description: >-
  A record arrives with the right code for a heart attack, and the heart attack
  was somebody else's. We search invented notes, give who, whether and when a
  place of their own, and find that a questionnaire score needs the same care.
date: 2023-07-15T00:00:00.000Z
weight: 140
tags:
  - interoperability
  - clinical-context
  - openehr
  - r
params:
  kind: lecture
---


The telephone rings, and it is the doctor on duty in the other town. A record we
sent under the signed sheet has arrived, and every code in it kept its meaning.

Our heart clinic keeps a folder on [303 patients examined at the Cleveland
Clinic in the 1980s](/lectures/interoperability/information/), but this record
does not come from it. It belongs to a woman invented for this chapter.

Her list of problems holds a heart attack, and the line of our map for that code
says equal. The doctor there reaches for the machine that traces the heartbeat.
The woman, who has been reading the screen over the doctor's shoulder, reads her
record back to us. "Heart attack," she says. "That was my mother."

"But the code is right," says the records officer, who keeps the clinic's
files. No program complained on the way, and no standard was broken. The doctor,
who signed the sheet, wants to know how a right code can make a wrong record.

## One code, five sentences

A code is a short label from an agreed list. Ours comes from **SNOMED CT**
(Systematized Nomenclature of Medicine Clinical Terms), a very large list of
clinical ideas with a number for each ([A Heart by Any Other
Name](/lectures/interoperability/terminology/)). Heart attack has one. Here are
five things somebody might write.

{{% lectures/table id="tbl-five" %}}

<div class="table-scroll">

| Sentence                           | Who        | Did it happen? |
|:-----------------------------------|:-----------|:---------------|
| She is having a heart attack.      | her        | yes, now       |
| Her mother had a heart attack.     | her mother | yes, earlier   |
| A heart attack has been ruled out. | her        | no             |
| She is afraid of a heart attack.   | her        | only feared    |
| She had a heart attack in 1998.    | her        | yes, in 1998   |

</div>

<!--slot-->
Table 1: Five sentences that can all end up under one code.
{{% /lectures/table %}}

A hurried person at a keyboard can give all five sentences in <a href="#tbl-five" class="quarto-xref">Table 1</a> the
same code, `22298006`.

The code says what was talked about. The sentence also says **who** had it,
**whether** it happened, **how sure** anybody is, **when**, and **who said so**.
These surroundings are the **context**. If they are lost on the way, a woman who
fears a heart attack arrives as a woman who has had one.

{{% lectures/code %}}

``` r
terms <- read.csv("../files/terms.csv", colClasses = "character")
pick <- function(name) terms$code[terms$display == name]
attack <- pick("Myocardial infarction")
family <- pick("FH: Myocardial infarction")
c(heart_attack = attack, family_history = family)
```

      heart_attack family_history 
        "22298006"    "266897007" 

``` r
five <- data.frame(
  sentence = c("She is having a heart attack.",
               "Her mother had a heart attack.",
               "A heart attack has been ruled out.",
               "She is afraid of a heart attack.",
               "She had a heart attack in 1998."),
  who = c("her", "her mother", "her", "her", "her"),
  happened = c("yes, now", "yes, earlier", "no", "only feared",
               "yes, in 1998"),
  code = attack)
five
```

                                sentence        who     happened     code
    1      She is having a heart attack.        her     yes, now 22298006
    2     Her mother had a heart attack. her mother yes, earlier 22298006
    3 A heart attack has been ruled out.        her           no 22298006
    4   She is afraid of a heart attack.        her  only feared 22298006
    5    She had a heart attack in 1998.        her yes, in 1998 22298006

{{% /lectures/code %}}

## What a search brings back

"Find me everybody who has had a heart attack," says the doctor. The records
officer does what most people would do and brings up every record that has the
code for heart attack or the words "heart attack".

To score a search we have to know the truth about every record, so we wrote
40 short notes of our own, one for each imaginary patient. For each
we know whether it tells of a heart attack that the patient has really had.

A note can be found and belong there, be **falsely found**, or be **missed**
although it belongs.

{{% lectures/walkthrough id="1" %}}
How good is a search for the code or the words?
<!--slot-->

1.  The search brings up 32 of the 40 notes.

2.  We read each one and count those that belong.

    13 of 32

3.  The rest were brought up falsely.

    32 - 13 = 19

4.  16 notes tell of one the patient has had. Some were left behind.

    16 - 13 = 3

{{% lectures/result %}}

The search found 13 rightly and 19
falsely, and missed 3. The missed notes say "MI" or
"infarct", from myocardial infarction, the medical name for a heart attack, and
nobody gave them a code.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

<a href="#fig-finds" class="quarto-xref">Figure 1</a> sorts the notes by what they really say. A good search would colour
the top bar and no other.

<figure id="fig-finds">
<img src="figures/fig-finds-1.svg" alt="Notes by what they really say, the found part coloured. The patient's own: 13 of 16 found. A relative's: 7 of 8 found. Ruled out: 7 of 7 found. Not yet known: 3 of 4 found. Only feared: 2 of 2 found. Something else: 0 of 3 found." loading="lazy">
<figcaption>Figure 1: Invented notes, coloured where the search brought them up. Only the top bar should be coloured.</figcaption>
</figure>

Every note that says there was **no** heart attack is on the list of people who
had one. The word or the code was there.

{{% lectures/keynumber %}}
19 of 32
<!--slot-->

notes that the search brought up do not tell of a heart attack that the patient
is known to have had.

{{% /lectures/keynumber %}}

We made these notes up, so the proportion says nothing about any real clinic.

{{% lectures/deeper %}}
Can a few rules read the word no?
<!--slot-->

The share of true cases that get found is called sensitivity, as in
[Nobody Told Me](/lectures/community-epidemiology/measurement/). A review of 97
studies that picked groups of patients out of real records noted that most of
those reading ordinary text did not say how they handled "no" or
"perhaps".[^1] Programs that read free text, language models among them,
face the same questions.

The first repair is a longer word list: add "infarct" and "MI". The second is to
drop every note that contains a word of denial.

{{% lectures/table %}}
<div class="table-scroll">

| Search               | Rightly | Falsely | Missed |
|:---------------------|--------:|--------:|-------:|
| Code or heart attack |      13 |      19 |      3 |
| Longer word list     |      16 |      21 |      0 |
| Then drop denials    |      15 |      14 |      1 |

</div>
<!--slot-->
Invented notes. Each repair moves the mistake.
{{% /lectures/table %}}

The longer list misses nobody and brings in more of the rest. The rule about
denial clears many false finds and throws out "No chest pain. Heart attack 2019.", where the
"no" is about something else. Relatives, fears and doubts are untouched. Real
programs use better rules than ours (the review names one, NegEx, built for
finding what a text denies), and real notes are longer and stranger than ours.

{{% lectures/code %}}

``` r
more <- either |
  grepl("infarct", notes$text, ignore.case = TRUE) |
  grepl("\\bMI\\b", notes$text)
denial <- "\\b(no|not|never|ruled out|excluded|wrong)\\b"
denied <- grepl(denial, notes$text, ignore.case = TRUE)
rules <- rbind("Code or heart attack" = score(either),
               "Longer word list" = score(more),
               "Then drop denials" = score(more & !denied))
rules
```

                         rightly falsely missed
    Code or heart attack      13      19      3
    Longer word list          16      21      0
    Then drop denials         15      14      1

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
notes <- read.table(sep = "|", header = TRUE, quote = "", text = "
text|coded|who|sure
Heart attack last night. Admitted.|1|self|yes
Seen after a heart attack in March.|1|self|yes
Heart attack in 1998. Well since.|1|self|yes
Old heart attack, seen on tracing.|1|self|yes
Letter: myocardial infarction.|1|self|yes
Had an MI in 2011. Takes tablets.|0|self|yes
Second infarct this year.|0|self|yes
Heart attack at 50. Records agree.|0|self|yes
Infarction confirmed, ward day 3.|1|self|yes
No chest pain. Heart attack 2019.|0|self|yes
MI five years ago. Follow-up.|0|self|yes
Treated abroad for a heart attack.|1|self|yes
Heart attack in 2015, again today.|1|self|yes
Heart attack 2007. Repeat tablets.|0|self|yes
Acute infarction. Stent placed.|1|self|yes
Rehabilitation after heart attack.|0|self|yes
Mother had a heart attack at 52.|1|family|yes
Father died of a heart attack.|1|family|yes
Brother had a heart attack in May.|0|family|yes
Family history: mother, heart attack.|1|family|yes
Her sister had an MI.|0|family|yes
Dad had a heart attack. Wants check.|0|family|yes
Mother's heart attack was in 1998.|1|family|yes
Uncle had a heart attack. He is well.|0|family|yes
Heart attack ruled out. Sent home.|1|self|no
Not a heart attack. Pulled muscle.|0|self|no
No evidence of a heart attack.|1|self|no
Tracing and blood: no heart attack.|0|self|no
Never had a heart attack.|0|self|no
?MI on arrival. Excluded next day.|1|self|no
Letter says heart attack. Wrong.|1|self|no
Possible heart attack. Await blood.|1|self|maybe
Chest pain. Cannot exclude infarct.|0|self|maybe
Suspected heart attack. Referred.|1|self|maybe
Heart attack or inflammation?|0|self|maybe
Worried it is a heart attack.|0|self|fear
Fears a heart attack like her father.|0|self|fear
Chest pain after lifting boxes.|0|-|-
Blood pressure check. No complaints.|0|-|-
Sprained ankle while gardening.|0|-|-
")
notes$code <- ifelse(notes$coded == 1, attack, "")
truth <- notes$who == "self" & notes$sure == "yes"
table(notes$who, notes$sure)
```

            
              - fear maybe no yes
      -       3    0     0  0   0
      family  0    0     0  0   8
      self    0    2     4  7  16

``` r
score <- function(found) {
  c(rightly = sum(found & truth),
    falsely = sum(found & !truth),
    missed = sum(!found & truth))
}
```

``` r
by_code <- notes$code == attack
by_word <- grepl("heart attack", notes$text, ignore.case = TRUE)
either <- by_code | by_word
rbind(code = score(by_code), words = score(by_word),
      either = score(either))
```

           rightly falsely missed
    code         9      10      7
    words       10      18      6
    either      13      19      3

``` r
groups <- c("The patient's own", "A relative's", "Ruled out",
            "Not yet known", "Only feared", "Something else")
says <- with(notes, ifelse(
  who == "family", groups[2], ifelse(
  sure == "no", groups[3], ifelse(
  sure == "maybe", groups[4], ifelse(
  sure == "fear", groups[5], ifelse(
  who == "self", groups[1], groups[6]))))))
says <- factor(says, levels = rev(groups))
bars <- data.frame(says = factor(levels(says), levels(says)),
                   all = as.vector(table(says)),
                   found = as.vector(tapply(either, says, sum)))
bars$right <- bars$says == groups[1]
alt_finds <- paste0(
  "Notes by what they really say, the found part coloured. ",
  paste0(rev(levels(says)), ": ", rev(bars$found), " of ",
         rev(bars$all), " found.", collapse = " "))
```

``` r
library(ggplot2)
ggplot(bars, aes(y = says)) +
  geom_col(aes(x = all), fill = "white", colour = "grey30",
           width = 0.62) +
  geom_col(aes(x = found, fill = right), width = 0.62) +
  geom_text(aes(x = all + 0.4, label = paste(found, "of", all)),
            hjust = 0) +
  scale_fill_manual(values = c(`TRUE` = "#0f7981",
                               `FALSE` = "#8a4b00"),
                    guide = "none") +
  scale_x_continuous(limits = c(0, 21), breaks = 0:3 * 5) +
  labs(x = "Notes", y = NULL) +
  theme(panel.grid.major.y = element_blank())
```

{{% lectures/then %}}
Can a few rules read the word no?
{{% /lectures/then %}}
{{% /lectures/code %}}

## Give each question its own box

A good paper form has a box for each thing it needs to know, such as whose
illness it was, whether it happened, since when and according to whom.

A record can have boxes too. A **terminology** such as SNOMED CT supplies the
words for what is being talked about, and an **information model** supplies the
boxes. Boxes with no agreed words hold six spellings of one disease, and words
with no boxes are what we just searched.

Now we search again and ask for three things at once. The code has to say heart
attack, the "who" box the patient and the "how sure" box yes.

{{% lectures/table id="tbl-search" %}}

<div class="table-scroll">

| Search              | Rightly | Falsely | Missed |
|:--------------------|--------:|--------:|-------:|
| Code only           |       9 |      10 |      7 |
| Words only          |      10 |      18 |      6 |
| Code or words       |      13 |      19 |      3 |
| Code and both boxes |      16 |       0 |      0 |

</div>

<!--slot-->
Table 2: Four ways to look for patients who have had a heart attack, on the invented notes.
{{% /lectures/table %}}

The last line of <a href="#tbl-search" class="quarto-xref">Table 2</a> is perfect, and that is no discovery. We filled in
the boxes ourselves, with the truth. In a clinic somebody busy fills them, and
some will be wrong or empty. An empty box must not be read as "yes, the
patient", a trap we know from
[Optional Means Missing](/lectures/interoperability/profiles/). A box does not
make anybody right, but it gives whoever knows the truth somewhere to write it.

Real standards have such boxes. In **FHIR** (Fast Healthcare Interoperability
Resources, from the organisation Health Level Seven, or HL7), a diagnosis record
is called a Condition. In release 4 (2019) its box for how sure offers
unconfirmed, provisional (a first opinion), differential (one of several
rivals), confirmed, refuted (ruled out) and entered in error.[^2] The
specification marks this box as one that changes the meaning of the whole. A
program that skips it turns "ruled out" into "has it".

{{% lectures/takeaway %}}

On the invented notes a search for the code or the words brought up
19 notes falsely and missed 3. Truthful
boxes for who and how sure found all 16 and nobody else.

{{% /lectures/takeaway %}}
{{% lectures/code %}}

``` r
# every note that speaks of a heart attack gets the code
notes$about <- ifelse(notes$sure == "-", "", attack)
in_boxes <- notes$about == attack &
  notes$who == "self" & notes$sure == "yes"
searches <- rbind("Code only" = score(by_code),
                  "Words only" = score(by_word),
                  "Code or words" = score(either),
                  "Code and both boxes" = score(in_boxes))
searches
```

                        rightly falsely missed
    Code only                 9      10      7
    Words only               10      18      6
    Code or words            13      19      3
    Code and both boxes      16       0      0

{{% /lectures/code %}}

## Two right ways to record her mother

There are two proper ways to record the woman's story. One puts the context
**inside the code**. SNOMED CT has a single concept meaning
"family history of heart attack", and the World Health Organization's ICD-10
(International Classification of Diseases, tenth revision) has a code, `Z82.4`,
for a family history of heart and circulation disease. The other way puts it
**in the structure**, since FHIR has a separate piece, FamilyMemberHistory, for
the health of relatives.

    Condition
      subject: this woman
      code: 266897007
      says: FH: Myocardial infarction
    FamilyMemberHistory
      patient: this woman
      relationship: mother
      condition: 22298006
      says: Myocardial infarction

In the first, the code says the trouble is in the family, without saying in
whom. In the second, "mother" has its own place, and the code is the plain
one for a heart attack.

Each is allowed. FHIR says that a diagnosis code may carry "history of"
something, and that what the code already says must then be understood from the
code. Trouble starts when one building uses both. A search that looks in
one place misses what is in the other. A patient recorded in both may be counted
twice, or the two may disagree. The woman on the telephone had a third, wrong
way, with the plain code on her own list and "mother" left behind in somebody's
head.

Neither way has won. A code that carries its
context is one field that any system can search. Boxes can say more, and are
more work. So **agree on one way for each case, and write it down**.

{{% lectures/code %}}

``` r
ways <- list(
  Condition = c(subject = "this woman",
                code = family,
                says = "FH: Myocardial infarction"),
  FamilyMemberHistory = c(patient = "this woman",
                          relationship = "mother",
                          condition = attack,
                          says = "Myocardial infarction"))
```

{{% /lectures/code %}}

## Draw a blood pressure once

"And our own patient," says the doctor, "the one from the first telephone call.
Is his blood pressure complete?" The call was made
up, but his row is real, and it says 145. Its
[source](https://doi.org/10.24432/C52P4X) calls this resting blood pressure, in
millimetres of mercury, on admission to hospital.

Instead of each hospital inventing its own boxes for a blood pressure, people who
know about it can draw them **once**, for everybody to use. Such a drawing is
called an **archetype**, and **openEHR** is a set of open specifications for
electronic health records built around them.[^3] Before drawing a form of
our own, we would look for a published one.

The openEHR archetype for blood pressure has room for the value, for the state
of the person (position, exertion, and things that might disturb, such as pain
or worry), and for how it was measured. <a href="#fig-pressure" class="quarto-xref">Figure 2</a> holds our folder against a
selection of those boxes.

<figure id="fig-pressure">
<img src="figures/fig-pressure-1.svg" alt="Boxes in three groups. Systolic: 145 mm Hg, probably. Diastolic: empty. Exertion: at rest. Position: empty. What might disturb: empty. Cuff size: empty. Place on the body: empty. Method: empty. Device: empty." loading="lazy">
<figcaption>Figure 2: Our folder fills 2 of these 9 boxes.</figcaption>
</figure>

The folder fills 2 of the 9. Even
"systolic", the higher of the two numbers in a blood pressure, is our reading,
because the description does not say which was kept. An archetype can ask about the arm
and the cuff, and cannot find out after the patient has gone home.

The openEHR overview makes our point about sentences. It treats "family history
of", "risk of", "fear of" and "no" as different kinds of statement, so that a
search for something observed does not bring up something feared.

{{% lectures/deeper %}}
Three layers, and how they relate to FHIR
<!--slot-->

openEHR keeps three things apart. A **reference model** holds the plain
building blocks, such as a quantity with its unit or a coded term, and software
is written against it. **Archetypes** say how those blocks make up one clinical
idea. **Templates** pick and narrow
archetypes for one form, message or document at one place. New clinical content
then means a new archetype or template, while the software stays.

The narrowing is familiar from
[Optional Means Missing](/lectures/interoperability/profiles/), where a profile
made a FHIR resource stricter for two partners. The starting points differ. An
archetype is written to be general, with many variations in one, while a FHIR
resource keeps a simple core and leaves further needs to extensions.

In one study, a data set on children's cancer with 260 items became 48
archetypes, which its authors judged feasible and useful.[^4] A review of 14
studies on keeping the meaning of records across systems advised against
promoting a single approach, and suggested that more than one kind of model may
be needed.[^5]

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
pressure <- read.csv("../../data/heart.csv")$trestbps[1]
drawing <- data.frame(
  group = rep(c("The value", "The person then",
                "How it was measured"), c(2, 3, 4)),
  box = c("Systolic", "Diastolic",
          "Exertion", "Position", "What might disturb",
          "Cuff size", "Place on the body", "Method", "Device"),
  ours = c(paste(pressure, "mm Hg, probably"), NA,
           "at rest", NA, NA,
           NA, NA, NA, NA))
drawing
```

                    group                box                ours
    1           The value           Systolic 145 mm Hg, probably
    2           The value          Diastolic                <NA>
    3     The person then           Exertion             at rest
    4     The person then           Position                <NA>
    5     The person then What might disturb                <NA>
    6 How it was measured          Cuff size                <NA>
    7 How it was measured  Place on the body                <NA>
    8 How it was measured             Method                <NA>
    9 How it was measured             Device                <NA>

``` r
rows <- c("h1", drawing$box[1:2], "h2", drawing$box[3:5],
          "h3", drawing$box[6:9])
drawing$y <- -match(drawing$box, rows)
heads <- data.frame(y = -match(c("h1", "h2", "h3"), rows),
                    label = unique(drawing$group))
drawing$filled <- !is.na(drawing$ours)
drawing$label <- paste0(drawing$box, ": ",
  ifelse(drawing$filled, drawing$ours, "not written"))
ggplot(drawing) +
  geom_rect(aes(xmin = 0, xmax = 10, ymin = y - 0.4,
                ymax = y + 0.4, fill = filled,
                linetype = filled), colour = "grey25") +
  geom_text(aes(x = 0.3, y = y, label = label), hjust = 0) +
  geom_text(data = heads, aes(x = 0, y = y - 0.1, label = label),
            hjust = 0, fontface = "bold") +
  scale_fill_manual(values = c(`TRUE` = "#bfe3e1",
                               `FALSE` = "white"),
                    guide = "none") +
  scale_linetype_manual(values = c(`TRUE` = "solid",
                                   `FALSE` = "dashed"),
                        guide = "none") +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
```

{{% /lectures/code %}}

## A score has a direction

The **PHQ-9** (Patient Health
Questionnaire) asks nine questions about depression over the last two weeks.
**LOINC** (Logical Observation Identifiers Names and Codes), a list of codes for
measurements and questions, has a code for the form (`44249-1`), one for each
question (the first is `44250-9`) and one for the total (`44261-6`).[^6] A
bare "12" says none of that. And the total is a screening score, a reason to
talk to somebody, never a diagnosis.

A score also points one way or the other. A file of students who answered online
in 2021, none of them our heart patients, holds the PHQ-9 and a stress
questionnaire of 14 questions.[^7] Seven of those are worded cheerfully, such
as feeling confident. The usual rule says to turn their answers round before
adding, so that a high total always means more stress. The file does not say
whether this has been done.

We clean it as in
[You Cannot Weigh Sadness](/lectures/psychological-statistics/constructs/),
leaving out ages outside 18 to 60 and answers given without reading. Then we
compare the stress total with the depression total by their **correlation**,
which is 0 when there is no straight-line link and 1 when the two rise in perfect
step.

{{% lectures/walkthrough id="2" %}}
What happens if we turn the cheerful questions round?
<!--slot-->

1.  Add each student's answers as stored. Among 3,188 students, the
    correlation with depression is

    0.65

2.  Now follow the usual rule. Answers run from 1 to 5.

    6 - answer, so 5 becomes 1

3.  Add again and compare once more.

    −0.01

{{% lectures/result %}}

Following the rule wipes out the link between stress and depression. The answers
had been turned already, and we turned them back.

{{% /lectures/result %}}
{{% /lectures/walkthrough %}}

[The constructs chapter](/lectures/psychological-statistics/constructs/) tests
this harder. What the file lacked was one line saying "already reversed". So with
each score we keep the form, its version, the answers and whether any were turned
round.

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
```

``` r
again <- mind[paste0("pss", 1:14)]
again[turned] <- 6 - again[turned]
stress_again <- rowSums(again) - 14
r <- c(as_stored = cor(mind$stress, mind$phq),
       turned_again = cor(stress_again, mind$phq))
round(r, 2)
```

       as_stored turned_again 
            0.65        -0.01 

{{% /lectures/code %}}

## What else went out under the signature

The record was wrong because the code named the disease and nothing carried the
rest of the sentence. Invented notes cannot say how often that happens in your
clinic, but your own records can.

The records officer writes one page to go with the sheet. A relative's illness is
recorded in a piece of its own, with "mother" in its place, and never as a plain
code on the patient's own list. The page says the same kind of thing for "ruled
out" and "suspected". It also asks whoever trusts a search to read some of what it
found and some of what it left.

The doctor reads the page and asks for the copies of every record that has gone to
the other town since the signature. Then the doctor opens the first one and looks
in each line for who, whether, how sure, when and according to whom, including
what sits only in a sentence where a code search will not see it.

[^1]: Shivade C, Raghavan P, Fosler-Lussier E, et al. (2014). A review of
    approaches to identifying patient phenotype cohorts using electronic health
    records. *Journal of the American Medical Informatics Association*.
    <https://doi.org/10.1136/amiajnl-2013-001935>

[^2]: HL7 (2019). *FHIR Release 4*, version 4.0.1: Condition,
    <https://hl7.org/fhir/R4/condition.html>, FamilyMemberHistory,
    <https://hl7.org/fhir/R4/familymemberhistory.html>, and Extensibility,
    <https://hl7.org/fhir/R4/extensibility.html>.

[^3]: openEHR Foundation. *Architecture Overview*, BASE Release 1.2.0,
    <https://specifications.openehr.org/releases/BASE/latest/architecture_overview.html>,
    and the blood pressure archetype, version 2, revision 2.0.17, CC BY-SA 4.0,
    <https://ckm.openehr.org/>, both as read in December 2026.

[^4]: Garde S, Hovenga E, Buck J, Knaup P (2007). Expressing clinical data
    sets with openEHR archetypes: a solid basis for ubiquitous computing.
    *International Journal of Medical Informatics*.
    <https://doi.org/10.1016/j.ijmedinf.2007.02.004> (we read the abstract)

[^5]: Palojoki S, Lehtonen L, Vuokko R (2024). Semantic interoperability
    of electronic health records: systematic review of alternative approaches
    for enhancing patient information availability. *JMIR Medical Informatics*.
    <https://doi.org/10.2196/53535>

[^6]: This material contains content from LOINC (<https://loinc.org>). LOINC
    is copyright Regenstrief Institute, Inc. and the Logical Observation
    Identifiers Names and Codes (LOINC) Committee and is available at no cost
    under the license at <https://loinc.org/license>. LOINC is a registered
    United States trademark of Regenstrief Institute, Inc.

[^7]: Su Z (2023). Data set of students' answers, CC BY 4.0.
    <https://doi.org/10.5281/zenodo.10423537>. The heart patients: Janosi A,
    Steinbrunn W, Pfisterer M, Detrano R (1989). *Heart Disease*. UCI Machine
    Learning Repository. <https://doi.org/10.24432/C52P4X>
