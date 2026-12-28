---
title: A File Nobody Can Find
description: >-
  Somebody asks which version of a file last year's number came from, and nobody
  can say. We write a label for our heart data, test twelve files of this site
  against the FAIR questions, and learn to know a file again by its fingerprint.
date: 2023-09-23T00:00:00.000Z
weight: 190
tags:
  - metadata
  - fair-data
  - r
  - interoperability
params:
  kind: lecture
---


The director, who pays for the clinic and wants to know what things cost, has an
old report of ours on the desk and a finger on one line of it, the share of
patients with heart disease. "Which file did this come from?" The records
officer, who has the clinic's files in their care, opens the shared drive.

The report came from the heart clinic where you work
([where the course begins](/lectures/interoperability/information/)), whose folder
holds 303 patients from the Cleveland Clinic of the 1980s, published without their
names.

## Three files and one question

Suppose the drive holds three files called `heart_final.csv`, `heart_final2.csv`
and `heart_new_FINAL.csv`, which we have made up for the story. Each is a plain
table with one line per patient.

The director suggests taking the one saved last. A file's date, however, records
when it was last saved, so an old file that somebody opens and saves again looks
the newest. The names help no more, since each file was final on the day it was
named.

Our folder itself gives a real example. The file `heart.csv` is a widely shared
copy. Its original is in the UCI Machine Learning Repository,[^1] a public
collection of data sets kept at the University of California, Irvine. If we count
the rows of both, they agree.

{{% lectures/walkthrough id="1" %}}
What separates our copy from the original?
<!--slot-->

1.  Count the rows of the copy and of the original.

    303 and 303

2.  Count the rows that differ from one another.

    302 and 303

3.  Look up the first patient, a man of 63. His chest pain, one
    complaint, is written as two different numbers.

    3 and 1

4.  His diagnosis, one verdict of no disease, is written two ways too.

    1 and 0

5.  Count the sick as a newcomer would, taking 1 or more to mean ill.

    165 and 139

{{% lectures/result %}}

The same number of rows, yet the copy has one patient twice and lacks another. A
reader who guesses its codes finds 165 sick patients
where there are 139.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
original <- read.csv("../../data/cleveland.csv")
c(nrow(heart), nrow(original))                 # rows
```

    [1] 303 303

``` r
c(nrow(unique(heart)), nrow(unique(original))) # different rows
```

    [1] 302 303

``` r
c(heart$cp[1], original$cp[1])                 # his chest pain
```

    [1] 3 1

``` r
c(heart$target[1], original$num[1])            # his diagnosis
```

    [1] 1 0

``` r
c(sum(heart$target == 1), sum(original$num > 0)) # "1 is ill"
```

    [1] 165 139

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

In the copy, 1 means *no* disease, as
[The Label That Lied](/lectures/biostatistics/independence/) shows. Other columns
are renumbered too. No program complained, and nothing that came with the copy
says who changed it or why. So the director's share could have been read either
way round, depending on which file it came from.

{{% lectures/deeper %}}
How the two files were compared
<!--slot-->

The two files list the patients in a different order, and there is no patient
number. So we match rows on six values that were not recoded: age, sex, blood
pressure, cholesterol, highest heart rate and one measurement from the tracing.

The patient who is missing from the copy is a
woman of 60 with disease. The one who
appears twice is 38 years old. The last table is the translation of
the chest pain codes: each number in the copy meets exactly one number in the
original. Such a table can be rebuilt only because the original still exists.

{{% lectures/code %}}

``` r
same <- c("age", "sex", "trestbps", "chol", "thalach", "oldpeak")
key <- function(d) do.call(paste, d[same])
lost <- original[!key(original) %in% key(heart), ]
lost
```

        age sex cp trestbps chol fbs restecg thalach exang oldpeak slope ca thal
    185  60   0  4      158  305   0       2     161     0       0     1  0    3
        num
    185   1

``` r
twice <- heart[duplicated(heart), ]
twice
```

        age sex cp trestbps chol fbs restecg thalach exang oldpeak slope ca thal
    165  38   1  2      138  175   0       1     173     0       0     2  4    2
        target
    165      1

``` r
partner <- original[match(key(heart), key(original)), ]
table(copy = heart$cp, original = partner$cp)
```

        original
    copy   1   2   3   4
       0   0   0   0 143
       1   0  50   0   0
       2   0   0  87   0
       3  23   0   0   0

{{% /lectures/code %}}
{{% /lectures/deeper %}}

## A label on the jar

A jar without a label stands at the back of a shelf. You would want to know what
is in it, who made it, when and from what, and whether you may eat it. Nobody
dares to taste it, so it waits until somebody throws it away.

A file needs the same kind of label, which is called **metadata**, meaning data
about data. The value 233 is data. Knowing that it is a cholesterol, in
milligrams per decilitre of blood, measured in the 1980s,
[turns it into information](/lectures/interoperability/information/). Written for
a whole file, the label is often called a data sheet, and researchers have
proposed that every data set come with one, as electronic parts do.[^2]

{{% lectures/table id="tbl-sheet" %}}

<div class="table-scroll">

| On the label   | Our heart file                                      |
|:---------------|:----------------------------------------------------|
| What is in it? | 303 rows of heart patients, 14 items each           |
| Who made it?   | Data: Cleveland Clinic. The copy: not recorded      |
| When?          | Patients seen in the 1980s. Copy made: not recorded |
| From what?     | The UCI original, with other codes                  |
| May I use it?  | Yes, under CC BY 4.0: name the source, flag changes |
| What to watch? | Diagnosis reversed; one patient twice, one missing  |

</div>

<!--slot-->
Table 1: A data sheet for our copy, cut to six lines.
{{% /lectures/table %}}

Every line of <a href="#tbl-sheet" class="quarto-xref">Table 1</a> comes from the notes of this site, and two of them are
admissions.

The fifth line is the **licence**, a written permission that says what others may
do. This one, Creative Commons Attribution (CC BY), lets anyone use, change and
pass on the data if they name the source. It also asks whoever passes on a
changed version to
[say that it was changed](https://creativecommons.org/licenses/by/4.0/legalcode.en).
Our copy reached us without that note, so we write it now.

{{% lectures/code %}}

``` r
sheet <- data.frame(
  ask = c("What is in it?", "Who made it?", "When?",
          "From what?", "May I use it?", "What to watch?"),
  answer = c(
    paste(nrow(heart), "rows of heart patients,", ncol(heart),
          "items each"),
    "Data: Cleveland Clinic. The copy: not recorded",
    "Patients seen in the 1980s. Copy made: not recorded",
    "The UCI original, with other codes",
    "Yes, under CC BY 4.0: name the source, flag changes",
    "Diagnosis reversed; one patient twice, one missing"
  )
)
```

{{% /lectures/code %}}

## Four questions for any file

In 2016 a large group of researchers, publishers and funders proposed that
research data should be **findable, accessible, interoperable and reusable**, or
**FAIR**.[^3] They had computer programs in mind as much as people.

An **identifier** is a name that means one thing and goes on meaning it. For data
sets the best known kind is the DOI (Digital Object Identifier). Our original has
one, 10.24432/C52P4X, which a registry keeps pointing to the right place. A web
address is weaker, because a site moves or the file behind it is quietly
replaced.

Each of the four can be asked as a question of our own files, and each time one
file does better than another.

{{% lectures/table %}}
<div class="table-scroll">

| The question | A file that does better, and one that does worse |
|:---------------------------|:-------------------------------------------|
| **Findable**. Can people learn that it exists? | Better is `kenya.csv`, a survey whose source has a DOI. Worse is `results.csv`, simulated, with none |
| **Accessible**. Can they get it, or learn how to ask? | Better is `heart.csv`, a download from this site. Worse is the invented `heart_final.csv`, on one drive |
| **Interoperable**. Can another system understand it? | Better is `bundle.json`, with public codes. Worse is `heart.csv`, with codes of its own |
| **Reusable**. May they use it, and trust it? | Better is `bundle.json`, with a licence and an origin. Worse is `registers.csv`, simulated, no licence of its own |

</div>
<!--slot-->
The four FAIR questions. Even the better files have gaps.
{{% /lectures/table %}}

The file `bundle.json` holds one synthetic patient, made by a program, in
[FHIR](/lectures/interoperability/resources/) (Fast Healthcare Interoperability
Resources, release R4 of 2019), a shared format for health records.
**Interoperable** means that another system can take the file in and
[understand what it says](/lectures/interoperability/levels/). Our heart file
fails there, since its 3 for chest pain means nothing without our notes.

{{% lectures/deeper %}}
The finer points behind the four letters
<!--slot-->

The paper of 2016 breaks the four words into fifteen principles. In plain words:

- **Findable.** Data and their description get a permanent identifier that is
  unique in the world. The description is rich, names the identifier of the data
  it describes, and is listed somewhere that can be searched.
- **Accessible.** Given the identifier, a standard, open and free method of
  communication fetches it. The method may demand proof of who you are and
  permission. The description stays available when the data are gone.
- **Interoperable.** Data and description use a formal, shared language for
  representing knowledge, take their terms from vocabularies that are FAIR
  themselves, and point to other data with a stated relation.
- **Reusable.** There are many accurate details, a clear licence, a detailed
  account of where the data came from, and the standards of the field are met.

The authors call these guiding principles. They do not prescribe a file format
or a particular technology.

{{% /lectures/deeper %}}

## We mark our own homework

The director wants to know how far our own files are from all this, so we picked a
dozen files of this site. Five are **simulated**, with invented
people and records: `followup.csv`, `registers.csv`, `catalogue.csv`,
`results.csv` and `access.csv`. One, `bundle.json`, is synthetic. The rest hold
real data.

Each gets six checks, answered yes, part or no. They ask whether it has an
identifier of its own, a licence, a **code book** saying what each column and
number means, an origin and a date, a version, and codes that anyone can look up.
The marks are ours, given by hand from the site's notes and scripts.

<figure id="fig-score">
<img src="figures/fig-score-1.svg" alt="A grid of twelve files by six checks, each tile marked yes, part or no. No file has an identifier of its own. Six have a clear licence and six a partial one. Most have a code book. Only three state a version. bundle.json has yes on every check but the identifier." loading="lazy">
<figcaption>Figure 1: Our marks for twelve files of this site, five of them simulated. ID is a permanent identifier of the file itself; part means that only its source has one.</figcaption>
</figure>

Look at the first column of <a href="#fig-score" class="quarto-xref">Figure 1</a>.

{{% lectures/keynumber %}}
0 of 12
<!--slot-->

files have a permanent identifier of their own. Some can only point to that of
their source.

{{% /lectures/keynumber %}}

Not even the files we made ourselves have one. Clear licences,
6 in all, came with files from outside. For the
simulated ones, the foot of each web page names a licence (CC BY-NC, no
commercial use), but nothing says that it covers the files, and it does not
travel with a download. Only 3 state a version.

The score is a judgement. You could give all twelve a version, because the
system that holds the site's source keeps every earlier state of each file,
though somebody who downloads one gets none of that. Tools made for judging FAIR
disagree as well. A study put two data sets through ten of them and got widely
varying results.[^4] So quote a score with the rules that made it. And only
a stranger trying to use a file can show that it works.

{{% lectures/deeper %}}
Why each mark is what it is
<!--slot-->
<div class="table-scroll">

| File | Reason |
|:----------------|:------------------------------------------------------|
| heart.csv | DOI of the original only. Changes unrecorded. Own codes |
| cleveland.csv | DOI of the source. Notes explain only the diagnosis column |
| hospitals.csv | As above, and our notes do not say when these patients came |
| followup.csv | Simulated. Script shows how, not when. Licence unclear |
| registers.csv | Simulated, same gaps. Every column explained |
| catalogue.csv | Simulated, same gaps. Each test has its LOINC code |
| results.csv | Simulated, same gaps. Standard codes only via the catalogue |
| access.csv | Simulated, same gaps. Users and roles in our own words |
| terms.csv | Codes of four owners, each with its terms. Releases given |
| bundle.json | Apache License 2.0, dated sample, public codes |
| kenya.csv | DOI of the source. CC0. One column named, not explained |
| weekly-deaths.csv | Source catalogue numbers and day given. Codes in the script |

</div>

CC0 is a statement that gives up the owner's rights, so that anyone may use the
data. LOINC (Logical Observation Identifiers Names and Codes) is a public list of
codes for laboratory tests and measurements.

{{% lectures/code %}}

``` r
why <- c(
  "DOI of the original only. Changes unrecorded. Own codes",
  "DOI of the source. Notes explain only the diagnosis column",
  "As above, and our notes do not say when these patients came",
  "Simulated. Script shows how, not when. Licence unclear",
  "Simulated, same gaps. Every column explained",
  "Simulated, same gaps. Each test has its LOINC code",
  "Simulated, same gaps. Standard codes only via the catalogue",
  "Simulated, same gaps. Users and roles in our own words",
  "Codes of four owners, each with its terms. Releases given",
  "Apache License 2.0, dated sample, public codes",
  "DOI of the source. CC0. One column named, not explained",
  "Source catalogue numbers and day given. Codes in the script")
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
score <- read.csv(text = "
file,id,licence,book,origin,version,codes
heart.csv,part,yes,yes,part,no,no
cleveland.csv,part,yes,part,yes,no,no
hospitals.csv,part,yes,part,part,no,no
followup.csv,no,part,yes,part,no,no
registers.csv,no,part,yes,part,no,no
catalogue.csv,no,part,yes,part,no,yes
results.csv,no,part,yes,part,no,part
access.csv,no,part,yes,part,no,no
terms.csv,no,part,yes,yes,yes,yes
bundle.json,no,yes,yes,yes,yes,yes
kenya.csv,part,yes,part,yes,no,no
weekly-deaths.csv,part,yes,yes,yes,yes,part")
checks <- names(score)[-1]
colSums(score[checks] == "yes")
```

         id licence    book  origin version   codes 
          0       6       9       5       3       3 

``` r
library(ggplot2)
titles <- c("ID", "licence", "code\nbook", "origin", "version",
            "codes")
tiles <- data.frame(
  file = factor(rep(score$file, length(checks)), rev(score$file)),
  check = factor(rep(titles, each = nrow(score)), titles),
  mark = unlist(score[checks]))
ggplot(tiles, aes(check, file, fill = mark)) +
  geom_tile(colour = "grey40", linewidth = 0.3) +
  geom_text(aes(label = mark, colour = mark)) +
  scale_fill_manual(values = c(yes = "#0f7981", part = "#f2ddbc",
                               no = "white"), guide = "none") +
  scale_colour_manual(values = c(yes = "white", part = "black",
                                 no = "black"), guide = "none") +
  scale_x_discrete(position = "top", expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(x = NULL, y = NULL) +
  theme(panel.grid.major = element_blank(),
        axis.ticks = element_blank())
```

{{% lectures/then %}}
Why each mark is what it is
{{% /lectures/then %}}
{{% /lectures/code %}}

## Findable does not mean open

"Are you proposing to put our patients on the internet?" the director asks.

No. A hospital's file can pass all four questions and never leave the building.
The world sees only the label, which says that the data set exists, who keeps it,
who may ask and how. The door stays locked, with a sign on it. The principles
allow for that, since getting the data may require permission.

The opposite failure is good data in a drawer and on no list. One team asked for
the data behind 516 research articles, 2 to 22 years old. Where the authors said
what had become of them, the odds that the data still existed (still there
against gone) fell by 17% for each year of age.[^5]

The cure is a **catalogue**, a searchable list of labels, written so that a
machine can read them too. The health officer, who answers
for the district's health, asks for its data to be listed in one. Our own entry, cut short, is written in a plain notation called
JSON, with names from schema.org (version 22.0, 2023), a shared vocabulary that
search engines read.

    {
      "@type": "Dataset",
      "name": "heart.csv",
      "description": "Recoded copy",
      "isBasedOn": "10.24432/C52P4X",
      "license": "CC BY 4.0",
      "version": "not stated",
      "@context": "https://schema.org"
    }

"isBasedOn" points to the original by its DOI, and the version line admits that
there is none.

The records officer asks what to do from now on, and the answer is short.[^6]

- Write the label on the day the file is made.
- Give each version its own number, and never put new values under an old one. A
  date in the name beats "final".
- State a licence. Without one, others may not assume that they can use it.
- Use public codes, and let the code book travel with the file.
- Keep the first file untouched, and write down how later ones were made.

Sharing data with a published paper is in
[Show Your Work](/lectures/data-visualization/reporting/), and the history of a
single value in [Good Enough for What?](/lectures/interoperability/quality/)

{{% lectures/code %}}

``` r
entry <- list(
  "@type" = "Dataset", name = "heart.csv",
  description = "Recoded copy",
  isBasedOn = "10.24432/C52P4X", license = "CC BY 4.0",
  version = "not stated",
  "@context" = "https://schema.org")
```

{{% /lectures/code %}}

## A fingerprint to know a file again

A version number depends on somebody remembering to change it. A fingerprint does
not, and a file has something like a person's one, a short string of letters and
digits computed from every character in it. Change anything and, for all
practical purposes, the string changes. The general name is a **hash**, or
checksum, and a common recipe is called MD5.

{{% lectures/walkthrough id="2" %}}
Somebody changed one value. Which one?
<!--slot-->

1.  Save the table twice. In the second copy, raise the first patient's
    cholesterol by one.

    233 becomes 234

2.  Take each fingerprint. Here are the first eight characters.

    a19f3e41 and 574c2400

3.  They differ. To find out where, compare every value of the two tables.

    303 rows × 14 columns = 4,242 values

4.  Count the values that differ.

    1, a cholesterol in row 1

{{% lectures/result %}}

The fingerprint told us that the files differ. Only the comparison told us
where.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
before <- tempfile()
after <- tempfile()
write.csv(heart, before, row.names = FALSE)
changed <- heart
changed$chol[1] <- 234 # his cholesterol, off by one
write.csv(changed, after, row.names = FALSE)
prints <- unname(tools::md5sum(c(before, after)))
prints
```

    [1] "a19f3e4197d9b5b37a022293b68a6459" "574c240094d65ee96d86678cd13de5c8"

``` r
where <- which(read.csv(before) != read.csv(after), arr.ind = TRUE)
where
```

         row col
    [1,]   1   5

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Our first saved copy has a different fingerprint from `heart.csv` itself,
although every value is the same, because the program put quotation marks round
the column names and ends its lines another way. A fingerprint belongs to the
file and says nothing about what the values mean. `heart.csv` keeps a steady
fingerprint with its diagnosis still reversed.

This site uses the idea on itself. Beside each chapter lies a list of
fingerprints of the files it was made from, and a test fails when one of them
changes.

{{% lectures/deeper %}}
MD5 can be fooled, and line endings count
<!--slot-->

MD5 is fine for noticing accidents. It is not safe against somebody who wants to
cheat, because two different files with the same MD5 can be made on purpose. The
internet engineers' note RFC 6151 (2011) says that MD5 is no longer acceptable
where that matters.[^7] For such cases use a stronger recipe, such as SHA-256,
which is what this site's list of fingerprints uses.

Computers end a line of text in one of two ways, and some tools convert one into
the other when they copy a file. The fingerprint then changes although no value
did. The site's own check removes that difference before it compares. Write
beside every published fingerprint the recipe and the exact file it belongs to.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
own <- unname(tools::md5sum("../../data/heart.csv"))
c(own == prints[1], identical(read.csv(before), heart))
```

    [1] FALSE  TRUE

{{% /lectures/code %}}

## What we can tell the director

The label of our heart file now has one more line, its MD5 fingerprint.

`f1800e98a8507551de5873226be1682b`

From now on, each report will carry the fingerprint of the file it came from,
which costs one line in the report. It will show that a file is the one the report
used, and it will not show that the file is right.

{{% lectures/takeaway %}}

Our copy and the original have 303 rows each, yet a newcomer would
count 165 sick patients in one and
139 in the other, and neither file says
what its codes mean, which a written label would.

{{% /lectures/takeaway %}}

The director points again at the line in the old report. You say that we cannot
tell which of the three files made it, because nothing was written down at the
time.

[^1]: Janosi, A., Steinbrunn, W., Pfisterer, M., & Detrano, R. (1989).
    *Heart Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).

[^2]: Gebru T, Morgenstern J, Vecchione B, Vaughan JW, Wallach H, Daumé H
    III, Crawford K (2021). Datasheets for datasets. *Communications of the
    ACM*, 64(12), 86-92. <https://doi.org/10.1145/3458723>

[^3]: Wilkinson MD, Dumontier M, Aalbersberg IJ and others (2016). The FAIR
    Guiding Principles for scientific data management and stewardship.
    *Scientific Data*, 3, 160018. <https://doi.org/10.1038/sdata.2016.18>

[^4]: Krans NA, Ammar A, Nymark P, Willighagen EL, Bakker MI, Quik JTK
    (2022). FAIR assessment tools: evaluating use and performance. *NanoImpact*,
    27, 100402. <https://doi.org/10.1016/j.impact.2022.100402>

[^5]: Vines TH, Albert AYK, Andrew RL and others (2014). The availability of
    research data declines rapidly with article age. *Current Biology*, 24(1),
    94-97. <https://doi.org/10.1016/j.cub.2013.11.014>

[^6]: Wilson G, Bryan J, Cranston K, Kitzes J, Nederbragt L, Teal TK
    (2017). Good enough practices in scientific computing. *PLOS Computational
    Biology*, 13(6), e1005510. <https://doi.org/10.1371/journal.pcbi.1005510>

[^7]: Turner S, Chen L (2011). *Updated Security Considerations for the MD5
    Message-Digest and the HMAC-MD5 Algorithms*, RFC 6151.
    <https://www.rfc-editor.org/rfc/rfc6151>
