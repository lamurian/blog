---
title: The Folder Travels
description: >-
  The other hospital asks again what 233 means, and this time we send the answer
  in the record itself. One record goes from end to end, then goes again with
  one step missing at a time. The last chapter of the course.
date: 2023-12-02T00:00:00.000Z
weight: 240
tags:
  - interoperability
  - fhir
  - health-informatics
  - r
params:
  kind: lecture
---


At the end of a long week the telephone rings. It is the hospital in the other
town, about the patient who travelled, the man of 63.

"Our note says two hundred and thirty-three," says the doctor on duty. "Two
hundred and thirty-three **what?**"

It is the question of
[the first day](/lectures/interoperability/information/). This time we are
ready. "So send it," says our own doctor. "Properly."

What does it take to send one record properly?

The call is our invention. The row is real: the first of 303
patients examined at the Cleveland Clinic in the 1980s, published without
names.[^1] So that there is somebody to ask for, we give him a name, Budi
Contoh (*contoh* is Indonesian for "example"), an identity number, a birth date
and the day of a visit, 24 March 2023. **All four are invented.**

The doctor's first idea is to type the units into his line and send that. The
records officer has seen how that ends: a line of numbers
[gets read with another code book](/lectures/interoperability/levels/), and
nothing in it says that it is his.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
# In this copy the diagnosis is written backwards: turn it round.
heart$disease <- heart$target == 0
terms <- read.csv("../files/terms.csv", colClasses = "character")
him <- heart[1, ]
him[c("age", "chol", "trestbps", "cp", "disease")]
```

      age chol trestbps cp disease
    1  63  233      145  3   FALSE

{{% /lectures/code %}}

## One record, from end to end

A surgical team counts its instruments aloud, and nobody thinks they have
forgotten how to count. Sending a record deserves the same dull care. So we
list the steps, each a small job that an earlier chapter taught, and do them in
order.

<figure id="fig-steps">
<img src="figures/fig-steps-1.svg" alt="A column of eleven boxes joined downwards. Ask for it, from Ask Politely. Find the person, from Is This the Same Person. May we send it, from Who Looked. Choose what is needed, from Nobody's Name Is in It. Add codes and units, from Lost in Translation. Make the pieces, from Small Pieces That Point at Each Other. Check them, from Optional Means Missing. Send, from Where Should the Records Live. Confirm arrival, from A Message at Three in the Morning. Read it there, from Connected Is Not Understood. Write it in the log, from Who Looked." loading="lazy">
<figcaption>Figure 1: Eleven steps for one record. Under each is the chapter that taught it.</figcaption>
</figure>

The first four steps of <a href="#fig-steps" class="quarto-xref">Figure 1</a> come before any packing. The other hospital
asks by name, birth date and number, to treat him. Our invented register holds
two men called Budi Contoh, so all three must agree. He has said, in our story,
that records may go out for his treatment until the end of the year. And we
choose only what answers: cholesterol, blood pressure, chest pain, and whether
the examination found a narrowed heart artery.

Then we pack. Each measurement gets a unit and a code from **LOINC** (Logical
Observation Identifiers Names and Codes). His typical angina, the textbook pain
of a heart short of blood, gets one from **SNOMED CT** (Systematized
Nomenclature of Medicine Clinical Terms), with our words beside it.[^2] Each
fact becomes a small piece that says whose it is and when, as **FHIR** (Fast
Healthcare Interoperability Resources, release 4 of 2019) lays it out. The
pieces go into one envelope, which we check before it leaves.

One choice needs care. No narrowed artery was found in him. The tempting move is
to send the code for coronary arteriosclerosis, hardening of the heart's
arteries, marked "ruled out".
[Our map](/lectures/interoperability/mapping/) calls that code only *related*:
the study counted a vessel narrowed by more than half, so a man with milder
hardening was also a "no". We send what was looked for, in words, with a plain
yes or no.

{{% lectures/walkthrough id="1" %}}
What happens to 233?
<!--slot-->

1.  In his row it is a bare number under a short nickname.

    233

2.  It gets a public name, cholesterol in serum, and a unit.

    LOINC 2093-3, 233 mg/dL

3.  It gets an owner, a day and a source, and a note of what we do not know.

    him, 24 March 2023, our clinic, fasting not known

4.  The other side reads it from the envelope alone.

    Cholesterol 233 mg/dL

{{% lectures/result %}}

The question "233 what?" is answered inside the record, before anybody
asks it.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
piece <- done$parcel$entry[[2]]$resource
term <- terms[terms$code == piece$code$coding[[1]]$code, ]
term$component
```

    [1] "Cholesterol"

``` r
done$seen["Cholesterol"]
```

    Cholesterol 
    "233 mg/dL" 

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

Here is that piece as it travels, cut down. The `subject` is the address of the
piece about him, and the `note` says what we do not know.

    {"resourceType": "Observation",
     "code": {"coding": [{
        "code": "2093-3"}]},
     "subject": {
      "reference": "Patient/heart-1"},
     "effectiveDateTime":
      "2023-03-24",
     "valueQuantity": {"value": 233,
      "unit": "mg/dL"},
     "note": [{
       "text": "fasting not known"}]}

Last, we send the envelope, wait until the other end says that
[it has arrived](/lectures/interoperability/messages/), and write one line in
the log: what left, for whom, why and when.

{{% lectures/deeper %}}
What our envelope still lacks
<!--slot-->

We pushed the record to them. They could as well have
[asked for it](/lectures/interoperability/requests/), and then the same steps
run when the question arrives.

It is not complete. FHIR R4 has tighter rules for vital signs, such as blood
pressure: among other things each needs a time, a value or a reason, and a
category saying that it is a vital sign.[^3] We sent the pair, with the day
and with a reason for the missing lower number. The category is a code that is
not on our list, so it is not there. Nothing is signed or encrypted, our check
is a handful of rules and not the official validator, and the consent and the
log are lists of our own, where FHIR has
[shapes for both](/lectures/interoperability/access/).

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(ggplot2)
steps <- data.frame(
  step = c("Ask for it", "Find the person", "May we send it?",
    "Choose what is needed", "Add codes and units",
    "Make the pieces", "Check them", "Send",
    "Confirm that it arrived", "Read it there",
    "Write it in the log"),
  taught = c("Ask Politely", "Is This the Same Person?",
    "Who Looked?", "Nobody's Name Is in It",
    "Lost in Translation",
    "Small Pieces That Point at Each Other",
    "Optional Means Missing", "Where Should the Records Live?",
    "A Message at Three in the Morning",
    "Connected Is Not Understood", "Who Looked?"))
steps$y <- -seq_len(nrow(steps))
ggplot(steps, aes(0, y)) +
  geom_segment(aes(x = 0, xend = 0, y = -1, yend = -11),
               colour = "#484d54") +
  geom_tile(width = 1.9, height = 0.82, fill = "#e4f0f1",
            colour = "#0f7981") +
  geom_text(aes(y = y + 0.17, label = paste0(-y, ". ", step)),
            fontface = "bold") +
  geom_text(aes(y = y - 0.19, label = taught)) +
  scale_x_continuous(limits = c(-1, 1)) +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        panel.grid.major = element_blank())
```

``` r
# The sheet has no name, number or date. ALL OF THIS IS INVENTED.
register <- data.frame(
  row = c(2, 1),            # two men with one name
  name = "Budi Contoh",
  born = c("1985-05-14", "1959-08-08"),
  number = c("9900000000000025", "9900000000000017"))
consent <- list(purpose = "treatment", until = "2023-12-31")
visit <- "2023-03-24"
question <- list(from = "other town", day = "2023-12-02",
  purpose = "treatment", name = "Budi Contoh",
  born = "1959-08-08", number = "9900000000000017",
  wants = c("cholesterol", "pressure", "pain", "narrowing"))
```

``` r
find_person <- function(q) {      # all three must agree
  hit <- register$number == q$number &
    register$born == q$born & register$name == q$name
  stopifnot(sum(hit) == 1)
  register$row[hit]
}
may_we <- function(q) {           # purpose and date
  q$purpose == consent$purpose && q$day <= consent$until
}
choose <- function(i, wants) {    # only what is asked
  p <- heart[i, ]
  list(cholesterol = p$chol, pressure = p$trestbps,
       pain = p$cp, narrowing = p$disease)[wants]
}
```

``` r
# our chest pain numbers, the code each is sent as, our words
pain_code <- c("0" = "84387000", "1" = "371807002",
               "2" = "29857009", "3" = "429559004")
pain_ours <- c("0" = "no chest pain", "1" = "atypical angina",
               "2" = "pain, not angina", "3" = "typical angina")
code_up <- function(x) {
  pain <- as.character(x$pain)
  list(
    cholesterol = list(code = "2093-3", value = x$cholesterol,
                       unit = "mg/dL"),
    pressure = list(code = "8480-6", value = x$pressure,
                    unit = "mm[Hg]"),
    pain = list(code = pain_code[[pain]],
                words = pain_ours[[pain]]),
    narrowing = list(value = x$narrowing,
      words = "Vessel narrowed by more than half"))
}
```

``` r
coded <- function(code, words = NULL) {
  if (is.null(code)) return(list(text = words))
  term <- terms[terms$code == code, ]
  system <- c(loinc = "http://loinc.org",
              snomed = "http://snomed.info/sct")[[term$system]]
  out <- list(coding = list(list(system = system, code = code,
                                 display = term$display)))
  out$text <- words
  out
}
quantity <- function(x) {
  out <- list(value = x$value)
  if (!is.null(x$unit)) out <- c(out, list(unit = x$unit,
    system = "http://unitsofmeasure.org", code = x$unit))
  out
}
make_pieces <- function(f, i) {
  who <- register[register$row == i, ]
  patient <- list(resourceType = "Patient",
    id = paste0("heart-", i),
    identifier = list(list(value = who$number)),
    name = list(list(text = who$name)),
    gender = c("female", "male")[heart$sex[i] + 1],
    birthDate = who$born)
  about <- list(reference = paste0("Patient/heart-", i))
  result <- function(id, code) {
    list(resourceType = "Observation", id = id,
         status = "unknown", code = code, subject = about,
         effectiveDateTime = visit,
         performer = list(list(display = "Our heart clinic")))
  }
  chol <- result("cholesterol",
    coded(f$cholesterol$code, f$cholesterol$words))
  chol$valueQuantity <- quantity(f$cholesterol)
  chol$note <- list(list(text = "fasting not known"))
  if (is.null(f$pressure$code)) {   # our nickname, no panel
    pressure <- result("pressure", coded(NULL, f$pressure$words))
    pressure$valueQuantity <- quantity(f$pressure)
  } else {                          # the pair, as FHIR asks
    pressure <- result("pressure", coded("85354-9"))
    pressure$component <- list(
      list(code = coded(f$pressure$code),
           valueQuantity = quantity(f$pressure)),
      list(code = coded("8462-4"),
           dataAbsentReason = list(text = "not in our sheet")))
  }
  pain <- list(resourceType = "Condition", id = "pain",
    code = coded(f$pain$code, f$pain$words), subject = about,
    recordedDate = visit)
  narrow <- result("narrowing", coded(NULL, f$narrowing$words))
  narrow$valueBoolean <- f$narrowing$value
  list(patient, chol, pressure, pain, narrow)
}
envelope <- function(pieces) {
  list(resourceType = "Bundle", type = "collection",
    entry = lapply(pieces, function(p) list(
      fullUrl = paste0("http://clinic.example/",
                       p$resourceType, "/", p$id),
      resource = p)))
}
```

``` r
check <- function(parcel) {
  all <- lapply(parcel$entry, `[[`, "resource")
  people <- sapply(all, function(p) {
    paste0(p$resourceType, "/", p$id)
  })
  wrong <- c()
  for (p in all[-1]) {   # every piece but the first, the Patient
    if (!p$subject$reference %in% people)
      wrong <- c(wrong, "whose")
    if (is.null(p$effectiveDateTime) && is.null(p$recordedDate))
      wrong <- c(wrong, "when")
    if (p$resourceType == "Condition" && is.null(p$code$coding))
      wrong <- c(wrong, "code")
    for (x in c(list(p), p$component)) {
      if (is.null(x$valueQuantity)) next
      if (is.null(x$valueQuantity$unit)) wrong <- c(wrong, "unit")
      if (is.null(x$code$coding)) wrong <- c(wrong, "code")
    }
  }
  unique(wrong)
}
```

``` r
send <- function(parcel) {          # the text on the wire
  jsonlite::toJSON(parcel, auto_unbox = TRUE, digits = NA)
}
receive <- function(wire) {
  list(record = jsonlite::fromJSON(wire, simplifyVector = FALSE),
       reply = "received")
}
# the other hospital's own words for public codes, and its book
their_words <- c("2093-3" = "Cholesterol",
  "85354-9" = "Blood pressure", "429559004" = "typical angina",
  "371807002" = "atypical angina", "29857009" = "chest pain",
  "84387000" = "no chest pain")
their_book <- c("1" = "typical angina", "2" = "atypical angina",
  "3" = "pain, not angina", "4" = "no chest pain")
read_there <- function(record) {    # from the envelope alone
  code_of <- function(p) p$code$coding[[1]]$code
  amount <- function(x) {
    if (is.null(x$valueQuantity)) return("not recorded")
    unit <- x$valueQuantity$unit
    if (identical(unit, "mm[Hg]")) unit <- "mm Hg"
    paste(c(x$valueQuantity$value, unit), collapse = " ")
  }
  seen <- c()
  for (p in lapply(record$entry, `[[`, "resource")) {
    code <- if (p$resourceType != "Patient") code_of(p)
    if (p$resourceType == "Patient") {
      born <- as.Date(p$birthDate)
      seen["Patient"] <- paste0(p$name[[1]]$text, ", born ",
        as.integer(format(born, "%d")), format(born, " %B %Y"))
    } else if (p$resourceType == "Condition") {
      seen["Chest pain"] <- if (is.null(code))
        their_book[[p$code$text]] else their_words[[code]]
    } else if (!is.null(p$valueBoolean)) {
      seen[p$code$text] <- if (p$valueBoolean) "yes" else "no"
    } else if (!is.null(p$component)) {
      upper <- amount(p$component[[1]])
      seen["Blood pressure"] <- paste0(upper, ", lower number ",
                                       amount(p$component[[2]]))
    } else {
      name <- if (is.null(code)) p$code$text else
        their_words[[code]]
      seen[name] <- amount(p)
    }
  }
  seen
}
log_it <- function(q, pieces, reply) {
  data.frame(day = q$day, to = q$from, why = q$purpose,
             about = pieces[[1]]$id, pieces = length(pieces),
             reply = reply)
}
```

``` r
send_record <- function(q, skip = "") {
  i <- if (skip == "person") {        # the first of that name
    register$row[register$name == q$name][1]
  } else find_person(q)
  if (skip != "permission") stopifnot(may_we(q))
  chosen <- choose(i, q$wants)
  if (skip == "turn") chosen$narrowing <- !chosen$narrowing
  facts <- code_up(chosen)
  if (skip == "codes") {              # our nicknames and numbers
    facts$cholesterol$code <- facts$pressure$code <- NULL
    facts$cholesterol$words <- "chol"
    facts$pressure$words <- "trestbps"
    facts$pain <- list(words = as.character(chosen$pain))
  }
  if (skip == "units") {
    facts$cholesterol$unit <- facts$pressure$unit <- NULL
  }
  pieces <- make_pieces(facts, i)
  parcel <- envelope(pieces)
  got <- receive(send(parcel))
  log <- if (skip != "log") log_it(q, pieces, got$reply)
  list(parcel = parcel, objections = check(parcel),
       seen = read_there(got$record), log = log)
}
done <- send_record(question)
length(done$objections)
```

    [1] 0

``` r
done$log
```

             day         to       why   about pieces    reply
    1 2023-12-02 other town treatment heart-1      5 received

{{% lectures/then %}}
What happens to 233?
{{% /lectures/then %}}

``` r
shown <- piece[c("resourceType", "code", "subject",
                 "effectiveDateTime", "valueQuantity", "note")]
shown$code$coding <- list(shown$code$coding[[1]]["code"])
shown$valueQuantity <- shown$valueQuantity[c("value", "unit")]
```

{{% /lectures/code %}}

## What the other doctor sees

The records officer will not call it done until they have seen the other end.
The program there gets the envelope and nothing else of ours. It has its own
words for the public codes.

{{% lectures/table id="tbl-there" %}}

<div class="table-scroll">

| On their screen                   | Value                                |
|:----------------------------------|:-------------------------------------|
| Patient                           | Budi Contoh, born 8 August 1959      |
| Cholesterol                       | 233 mg/dL                            |
| Blood pressure                    | 145 mm Hg, lower number not recorded |
| Chest pain                        | typical angina                       |
| Vessel narrowed by more than half | no                                   |

</div>

<!--slot-->
Table 1: What the other hospital reads, from the envelope alone. The visit is dated 24 March 2023, an invented day.
{{% /lectures/table %}}

Set beside our own row, all 5 lines of <a href="#tbl-there" class="quarto-xref">Table 1</a> agree. We wrote
both ends, so that shows only that nothing was lost
between them. A partner's software, with habits of its own, is the real test.

Read what is absent, too: medicines, allergies, anything after that visit, all
of which a stranger
[might need at night](/lectures/interoperability/profiles/). And "no" is what an
examination found on one day, in a study of the 1980s. It says nothing about his
heart now.

{{% lectures/code %}}

``` r
born <- register$born[register$row == find_person(question)]
ours <- c(
  "Patient" = paste("Budi Contoh, born", day_words(born)),
  "Cholesterol" = paste(him$chol, "mg/dL"),
  "Blood pressure" = paste(him$trestbps,
                           "mm Hg, lower number not recorded"),
  "Chest pain" = pain_ours[[as.character(him$cp)]],
  "Vessel narrowed by more than half" =
    if (him$disease) "yes" else "no")
same <- done$seen[names(ours)] == ours
sum(same)
```

    [1] 5

``` r
stopifnot(all(same))
```

{{% /lectures/code %}}

## Leave one step out

The director, who pays for the steps, asks whether we need all of them. So we
leave out one at a time, send anyway, and see what the other side gets.

{{% lectures/table id="tbl-broken" %}}

<div class="table-scroll">

| Left out | What arrives | Stopped? |
|:----------------------------|:----------------------------------|:--------|
| Finding the person (name only) | another man's cholesterol, 250 mg/dL | no |
| Asking whether we may | all of it, whether he agreed or not | no |
| Codes | chest pain read as "pain, not angina" | yes |
| Units | cholesterol "233", of what? | yes |
| Turning the diagnosis round | narrowed vessel: yes | no |
| Writing the log | all of it, and no note of what left | no |

</div>

<!--slot-->
Table 2: One step missing each time. The last column is our own check, at our own door.
{{% /lectures/table %}}

All 6 envelopes of <a href="#tbl-broken" class="quarto-xref">Table 2</a> were delivered and opened
without complaint. The fifth is a trap of our own: our copy of the data writes
the diagnosis backwards, and without the
[repair](/lectures/biostatistics/independence/) a man in whom no narrowing was
found arrives with one.

{{% lectures/keynumber %}}
4 of 6
<!--slot-->

broken sendings pass our check without a murmur.

{{% /lectures/keynumber %}}

The check saw a missing unit and a missing code. It cannot see that the record
is another man's, though the birth date on it would give that away, if somebody
there reads it. Nor that a yes should be a no, or that nobody agreed. Those
links are held by habits: a clean register of people, data checked against their
source, a log that somebody reads.

{{% lectures/takeaway %}}

A check finds what is missing. A wrong fact, neatly filled in, walks straight
past it.

{{% /lectures/takeaway %}}

Sensible people disagree about a record that fails the check. One side would
hold it back, since a bare number can mislead more than silence. The other says
that the man is ill tonight: send it, and label every gap. We would send what we
are sure of, say what is missing, and pick up the telephone.

{{% lectures/code %}}

``` r
left_out <- c(person = "Finding the person (name only)",
  permission = "Asking whether we may", codes = "Codes",
  units = "Units", turn = "Turning the diagnosis round",
  log = "Writing the log")
broken <- lapply(names(left_out), send_record, q = question)
names(broken) <- names(left_out)
stopped <- sapply(broken, function(b) length(b$objections) > 0)
stopped
```

        person permission      codes      units       turn        log 
         FALSE      FALSE       TRUE       TRUE      FALSE      FALSE 

``` r
unharmed <- function(k) identical(broken[[k]]$seen, done$seen)
c(unharmed("permission"), unharmed("log"))
```

    [1] TRUE TRUE

``` r
get <- function(k, line) broken[[k]]$seen[[line]]
arrives <- c(
  paste("another man's cholesterol,",
        get("person", "Cholesterol")),
  "all of it, whether he agreed or not",
  paste0("chest pain read as \"",
         get("codes", "Chest pain"), "\""),
  paste0("cholesterol \"", get("units", "Cholesterol"),
         "\", of what?"),
  paste("narrowed vessel:",
        get("turn", "Vessel narrowed by more than half")),
  "all of it, and no note of what left")
```

{{% /lectures/code %}}

## Who keeps it running

Our steps ran in a blink, for one man. Next year a code is retired, a server is
replaced and the records officer goes on leave. Three questions need an answer
before that.

- **Who pays?** The sender does the work and
  [the receiver gains](/lectures/interoperability/levels/), so the sender needs
  something back, or a rule, or both.
- **Who decides?** The map of codes, the register of people and the rules on who
  may look each need a named owner.
- **Who keeps it alive?** Standards get new versions. FHIR had its Release 5 in
  March 2023, while most systems used Release 4.

Answers of this kind are called **governance**. A country can give some at
once. In Indonesia, a circular of the Ministry of Health of 4 May 2023 asks
every health facility to have, by 31 December 2023, electronic records that can
exchange with the national platform, SATUSEHAT, using FHIR. It names the code
lists: SNOMED CT, LOINC, the national dictionary of medicines and devices (KFA),
and ICD-10 and ICD-9-CM, from the International Classification of
Diseases.[^4] Behind it stands a regulation, Permenkes 24/2022, which we
have not read.

A circular can name a standard. It cannot map a clinic's own chest pain. A
study published later, in 2025, went through a chat group of the platform's
developers, from December 2022 to January 2023. Of 107
messages about trouble, 61 concerned the server,
37 turning local data into standard codes and
9 choosing a
[profile](/lectures/interoperability/profiles/).[^5]

And what is it all for, beyond one telephone call? One answer is a **learning
health system**: records made in care are used, with trust and safeguards, to
find things out, which then come back to care.[^6] The author of this
course builds a project in this field, [Konsulin](/work/konsulin/), so weigh any
fondness for FHIR accordingly.

## Six mistakes and eight questions

Much of what goes wrong is cheap to prevent.

{{% lectures/table %}}
<div class="table-scroll">

| The mistake                       | Instead                               |
|:-----------------------------------|:-----------------------------------|
| A number with no unit             | Keep the two together                 |
| A code with no list or version    | Send both                             |
| Our own words thrown away         | Keep them beside the code             |
| "None" where nobody asked         | Say why it is empty                   |
| Matching people on a number alone | Check name and birth date too         |
| Testing on tidy examples only     | Read back real cases with the partner |

</div>
<!--slot-->
Six mistakes this course has met, and what to do instead.
{{% /lectures/table %}}

On Monday, ask these about any record that leaves your building.

1.  Who asks, why, and may we answer?
2.  How do we know it is the same person?
3.  What is the least that answers?
4.  Has every number a unit, and every code its list?
5.  What is written where we do not know?
6.  Has the receiver read a test record back to us?
7.  How do we learn that it arrived?
8.  Who answers when it is wrong, and next year?

## What we left out

Genomics, the study of a person's genes. Imaging, beyond a paragraph.
Telemedicine, care at a distance, which has a chapter in
[the next course](/lectures/digital-health/telehealth/). Language models that turn free text into
codes. Security engineering: encryption, keys, networks. For further reading,
there are two thick textbooks.[^7]

## Which chapter for which trouble

### Why records do not travel

- A bare number:
  [What the Folder Does Not Say](/lectures/interoperability/information/)
- One patient, many places:
  [One Patient, Five Folders](/lectures/interoperability/records/)
- Sent, opened, misread:
  [Connected Is Not Understood](/lectures/interoperability/levels/)
- Too many wires:
  [Where Should the Records Live?](/lectures/interoperability/exchange/)

### The shape of a record

- Dates and blanks:
  [A Place for Everything](/lectures/interoperability/structure/)
- News between machines:
  [A Message at Three in the Morning](/lectures/interoperability/messages/)
- Sending a part:
  [Small Pieces That Point at Each Other](/lectures/interoperability/resources/)
- Asking for a part:
  [Ask Politely](/lectures/interoperability/requests/)
- Valid but empty:
  [Optional Means Missing](/lectures/interoperability/profiles/)

### The meaning of a record

- Counting diseases:
  [The Drawer Called Other](/lectures/interoperability/classification/)
- Many words, one disease:
  [A Heart by Any Other Name](/lectures/interoperability/terminology/)
- Laboratory results:
  [Two Hundred of What?](/lectures/interoperability/laboratory/)
- One code list into another:
  [Lost in Translation](/lectures/interoperability/mapping/)
- Ruled out, or her mother's:
  [Not Her, Her Mother](/lectures/interoperability/context/)

### Many places, one question

- Two records, one person:
  [Is This the Same Person?](/lectures/interoperability/identity/)
- Data fit for a question:
  [Good Enough for What?](/lectures/interoperability/quality/)
- Patients who may not leave:
  [Four Hospitals, One Question](/lectures/interoperability/common-model/)
- Reports typed by hand:
  [Typed Again Every Monday](/lectures/interoperability/aggregate/)
- Which file was it:
  [A File Nobody Can Find](/lectures/interoperability/metadata/)

### Trust, use and practice

- Names removed, still known:
  [Nobody's Name Is in It](/lectures/interoperability/privacy/)
- Who opened the record:
  [Who Looked?](/lectures/interoperability/access/)
- Warnings nobody reads:
  [The Alarm That Cried Wolf](/lectures/interoperability/decision-support/)
- A system nobody uses:
  [The System Nobody Used](/lectures/interoperability/adoption/)

## The folder again

The voice on the telephone reads it back. "Cholesterol 233 milligrams
per decilitre. Typical angina. No narrowed vessel when you looked. Any
medicines?"

Our folder never held any, and we say so.

The folder is still on the doctor's desk, with its 303 patients. We
have sent a few facts about one. The others wait until somebody rings about them.

The other courses asked what its numbers say, and how we know. This one asked
whether they still say it somewhere else.

The doctor picks up the folder, hesitates, and hands it to the records officer,
who writes a date on the cover.

Then the telephone rings once more. This time it is the ministry. "Good. Now do it
for a whole province, every day."

That is the end of this course. What must stand behind the screen, so that the
record is there at all, is the business of the next one:
[Digital Health Systems and Infrastructure](/lectures/digital-health/).

[^1]: Janosi A, Steinbrunn W, Pfisterer M, Detrano R (1989). *Heart Disease*
    &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>. Licensed under
    [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). We use the
    Cleveland records in the widely shared `heart.csv` version.

[^2]: This material contains content from LOINC (<https://loinc.org>). LOINC
    is copyright Regenstrief Institute, Inc. and the Logical Observation
    Identifiers Names and Codes (LOINC) Committee and is available at no cost
    under the license at <https://loinc.org/license>. LOINC is a registered
    United States trademark of Regenstrief Institute, Inc. SNOMED CT is
    copyright SNOMED International; use in a system needs a licence, free in
    member countries.

[^3]: HL7 International (2019). *FHIR Release 4 (version 4.0.1): Observation,
    vital signs profile*.
    <https://hl7.org/fhir/R4/observation-vitalsigns.html>

[^4]: Ministry of Health of Indonesia, Directorate General of Health
    Services (4 May 2023). Circular HK.02.02/D/7093/2023, in Indonesian.
    <https://keslan.kemkes.go.id/unduhan/fileunduhan_1683252264_905012.pdf>

[^5]: Heryawan L, Mori Y, Yamamoto G, et al. (2025). Fast Healthcare
    Interoperability Resources (FHIR)-Based Interoperability Design in
    Indonesia: Content Analysis of Developer Hub's Social Networking Service.
    *JMIR Formative Research*, 9, e51270. <https://doi.org/10.2196/51270>

[^6]: Friedman CP, Wong AK, Blumenthal D (2010). Achieving a nationwide
    learning health system. *Science Translational Medicine*, 2(57).
    <https://doi.org/10.1126/scitranslmed.3001456>

[^7]: Benson T, Grieve G (2021). *Principles of Health Interoperability:
    FHIR, HL7 and SNOMED CT* (4th ed.). Springer.
    <https://doi.org/10.1007/978-3-030-56883-2>. Shortliffe EH, Cimino JJ, eds.
    (2021). *Biomedical Informatics* (5th ed.). Springer.
    <https://doi.org/10.1007/978-3-030-58721-5>. We have seen only their lists
    of chapters.
