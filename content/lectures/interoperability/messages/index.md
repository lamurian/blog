---
title: A Message at Three in the Morning
description: >-
  While the clinic sleeps, a laboratory computer sends ours a few lines of bars
  and carets. We read them piece by piece, build one ourselves, lose the reply
  on purpose and see why one result can end up in a record twice.
date: 2023-03-25T00:00:00.000Z
weight: 60
tags:
  - interoperability
  - r
  - hl7
  - messaging
math: true
params:
  kind: lecture
---


It is three in the morning on 25 March, and everybody at the heart clinic where
you are new has gone home. A laboratory computer across town, which never
sleeps, finishes its paperwork and sends this to the clinic's computer.

    MSH|^~\&|LAB|HILL|EMR|HEART|
      202303250300||ORU^R01^ORU_R01|
      L000417|T|2.5.1
    PID|1||9900000000000017^^^HEART||
      CONTOH^BUDI||19590808|M
    OBR|1|C0411^HEART|L0932^HILL|
      2093-3^Cholesterol^LN|||
      202303241015||||||||||||||||||F
    OBX|1|NM|2093-3^Cholesterol^LN||
      233|mg/dL^^UCUM|||||F

The message is about the patient in our folder who
[fell ill in another town](/lectures/interoperability/information/). The folder
holds 303 real patients, examined at the Cleveland Clinic in the 1980s and
published without their names. He is its first row, a man
coded as 63 years old whose cholesterol, a fatty substance in the
blood, was 233 mg/dL.[^1] That row is real.
His name, identity number, birth date, the hours, the places and every reference
number in the message are **invented**. *Contoh* is Indonesian for "example". A
line too long for your screen is folded, and its second part set in.

"Did the cat walk on the keyboard?" asks the doctor at breakfast. The records
officer, who files what the clinic receives, says that it is a complete report
and that both computers understood it, and sits down to take it apart.

{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
one <- heart[1, ] # the first patient in the folder
terms <- read.csv("../files/terms.csv", colClasses = "character")
test <- terms[terms$code == "2093-3", ]
test_code <- paste(test$code, test$component, "LN", sep = "^")
unit <- terms$code[terms$code == "mg/dL"]

# Our sheet holds no name, number or date. These are invented.
name <- "CONTOH^BUDI"
number <- "9900000000000017"
born <- "19590808"
drawn <- "202303241015" # blood taken
sent <- "202303250300"  # message written
sex <- ifelse(one$sex == 1, "M", "F")

segment <- function(...) paste(c(...), collapse = "|")
empty <- function(n) rep("", n)

msh <- segment("MSH", "^~\\&", "LAB", "HILL", "EMR", "HEART",
               sent, "", "ORU^R01^ORU_R01", "L000417", "T",
               "2.5.1")
pid <- segment("PID", "1", "", paste0(number, "^^^HEART"), "",
               name, "", born, sex)
obr <- segment("OBR", "1", "C0411^HEART", "L0932^HILL",
               test_code, empty(2), drawn, empty(17), "F")
obx <- segment("OBX", "1", "NM", test_code, "", one$chol,
               paste0(unit, "^^UCUM"), empty(4), "F")
result <- paste(c(msh, pid, obr, obx), collapse = "\r")
```

{{% /lectures/code %}}

## Somebody should be told

The doctor has a better idea, which is to let the laboratory write a sentence. "Mr
Contoh's cholesterol yesterday was 233." Anybody can read that.

Anybody, except the program that has to file it. The next laboratory writes "233
(Contoh, B., cholest.)", and the program is lost. A record gives each fact
[a place of its own](/lectures/interoperability/structure/). Between two
computers, both sides must also agree on those places before anything is sent.

So picture a printed form sent by telegraph, its boxes always in the same order.
It is filled in when something happens, such as a patient being admitted or a
result being ready. An **event** in the real world makes a **message**, and the message goes
out without anybody asking.

The form our computers share is **HL7 version 2.5.1**, published in 2007 by
Health Level Seven, an organisation that writes standards.[^2] Version 2 goes
back to 1988. The `ORU^R01` in the first line says that this message is an
observation result, sent unasked.

A message is a stack of lines called **segments**, and each begins with three
letters that say what it is about.

{{% lectures/table %}}
<div class="table-scroll">

| Segment | What it holds                             |
|---------|-------------------------------------------|
| `MSH`   | the header: from whom, to whom, what kind |
| `PID`   | the patient                               |
| `OBR`   | the request that the result answers       |
| `OBX`   | one result                                |

</div>
<!--slot-->
The four lines of our message.
{{% /lectures/table %}}

Six results would make six `OBX` lines. The `T` near the end of the header marks
a training message, so nobody should treat Budi as real.

## Cut it at the bars

A segment has no labels. The upright bar cuts it into **fields**, and a field's
meaning is its place. The fifth field of a result line, for one, is always the
value.
Inside a field, the caret `^` cuts smaller pieces, the **components**.

The receiver need not guess this punctuation, because the header announces it.
The bar comes straight after `MSH`, then four marks, `^~\&`. These separate
components, repeat a field, escape (more on that soon) and cut a component
smaller still. So to read a line, cut and count, as in <a href="#fig-fields" class="quarto-xref">Figure 1</a>.

<figure id="fig-fields">
<img src="figures/fig-fields-1.svg" alt="Eleven numbered rows. Field 1 holds 1. Field 2 holds NM, the kind of value. Field 3 is cut into 2093-3, Cholesterol and LN, the test. Field 4 is empty. Field 5 holds 233, the value. Field 6 is cut into mg/dL, an empty piece and UCUM, the unit. Fields 7 to 10 are empty. Field 11 holds F, the status." loading="lazy">
<figcaption>Figure 1: The result line of our invented message, cut at its bars. An empty field keeps its number.</figcaption>
</figure>
{{% lectures/walkthrough id="1" %}}
What does the last line of the message say?
<!--slot-->

1.  Cut at every bar. The first piece is the name of the segment, `OBX`: a
    result. Count the rest from 1.

2.  Field 2 says what kind of value comes: `NM`, a
    number.

3.  Field 3 says which test. Cutting it at the carets gives a code, a name that
    we shortened and the list the code comes from. `LN` is LOINC (Logical
    Observation Identifiers Names and Codes), a public catalogue of
    tests.[^3]

    `2093-3`, `Cholesterol`,
    `LN`

4.  Field 5 is the value and field 6 its unit, spelled as in UCUM, the Unified
    Code for Units of Measure.

    233 mg/dL

5.  Field 11 is the status: `F` for final.

{{% lectures/result %}}

The line reports a final cholesterol result of 233
mg/dL.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
read_message <- function(x) {
  lines <- strsplit(x, "\r")[[1]]
  parts <- strsplit(lines, "|", fixed = TRUE)
  names(parts) <- sapply(parts, `[`, 1)
  parts
}
# Field n of a segment, component k.
field <- function(parts, seg, n, k = 1) {
  # In MSH the first bar is itself field 1.
  place <- if (seg == "MSH") n else n + 1
  strsplit(parts[[seg]][place], "^", fixed = TRUE)[[1]][k]
}
got <- read_message(result)
got$OBX
```

     [1] "OBX"                   "1"                     "NM"                   
     [4] "2093-3^Cholesterol^LN" ""                      "233"                  
     [7] "mg/dL^^UCUM"           ""                      ""                     
    [10] ""                      ""                      "F"                    

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

The line does not say whose result it is. `PID` does that. Nor does it say when.
The time at the top, three in the morning, is when the message was written. The
blood was taken at a quarter past ten the day before, which is in field 7 of
`OBR`. The long row of bars after it holds empty places, so that what follows
stays in position. In this kind of message the place is the only label, so if one bar is
lost, every field after it is read as something else.

{{% lectures/deeper %}}
Why counting in the header is different
<!--slot-->

In every other segment, field 1 is what follows the first bar. In `MSH` the
first bar itself is field 1, because it tells the receiver what the bar is. So
the four marks are field 2, the sending program (`LAB`) is field 3, the message
type is field 9, the message's own number is field 10 and the version is field
12. A program that forgets this reads every header field one place off.

The end of a segment is not a matter of choice. It is always a carriage return,
the invisible character left over from typewriters. The other marks may be
changed by the sender, as long as the header says so.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
library(ggplot2)
fields <- strsplit(obx, "|", fixed = TRUE)[[1]][-1]
boxes <- do.call(rbind, lapply(seq_along(fields), function(n) {
  piece <- strsplit(fields[n], "^", fixed = TRUE)[[1]]
  if (length(piece) == 0) piece <- ""
  share <- switch(as.character(n), "3" = c(2, 3, 1),
                  "6" = c(2.4, 1.2, 2.4), 1)
  right <- 1 + 5.8 * cumsum(share) / sum(share)
  data.frame(n = n, text = piece,
             left = c(1, head(right, -1)), right = right)
}))
means <- data.frame(n = c(2, 3, 5, 6, 11), text = c("kind",
  "which test", "value", "unit", "status"))
ggplot(boxes) +
  geom_rect(aes(xmin = left, xmax = right,
                ymin = n - 0.42, ymax = n + 0.42,
                fill = text != ""),
            colour = "#0f7981") +
  geom_text(aes((left + right) / 2, n, label = text)) +
  geom_text(aes(0.45, n, label = n),
            data = data.frame(n = 1:11)) +
  geom_text(aes(7.1, n, label = text), data = means, hjust = 0) +
  annotate("text", x = 0.45, y = 0, label = "field",
           fontface = "bold") +
  scale_fill_manual(values = c("TRUE" = "#e3f0f1",
                               "FALSE" = "#ffffff"),
                    guide = "none") +
  scale_y_reverse() +
  coord_cartesian(xlim = c(0, 9.3)) +
  theme(axis.text = element_blank(), axis.title = element_blank(),
        panel.grid.major = element_blank())
```

{{% lectures/then %}}
What does the last line of the message say?
{{% /lectures/then %}}
{{% /lectures/code %}}

## There and back again

The records officer trusts nothing that they have not put together on their own
desk. So we build this message ourselves from one row of the folder, and cut it
up again with a few lines of code.

233 went in, and 233 came out. A round trip like this shows that
the two ends agree on the form, and it cannot show that the number is right.

Now suppose the laboratory adds a remark, `cloudy|repeat`. The receiver would
take that bar for the end of the field, and every later field would slide one
place along. So the sender swaps each mark inside a text for a code between two
backslashes, an **escape sequence**, and the receiver swaps it back.

The remark travels as `cloudy\F\repeat`, where `F` stands for the field bar, and
arrives as it was written.

{{% lectures/deeper %}}
Why the order of swapping matters
<!--slot-->

The sender must swap the backslash first. If it swaps the bar first, the two
backslashes that it has just written get swapped again, and the text arrives
garbled. The receiver must go through the text once, from left to right: undoing
one kind of code after another can find a false code between two real ones.

The standard has further sequences, for highlighting, for other alphabets and
for raw bytes, and leaves room for local ones.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
value <- as.numeric(field(got, "OBX", 5))
c(sent = one$chol, received = value)
```

        sent received 
         233      233 

``` r
stopifnot(value == one$chol)
```

``` r
marks <- c(E = "\\", F = "|", S = "^", T = "&", R = "~")
escape <- function(x) {
  # The backslash (E) must go first.
  for (m in names(marks)) {
    x <- gsub(marks[m], paste0("\\", m, "\\"), x, fixed = TRUE)
  }
  x
}
unescape <- function(x) {
  found <- gregexpr("\\\\[EFSTR]\\\\", x)
  regmatches(x, found) <- lapply(regmatches(x, found),
    function(m) unname(marks[substr(m, 2, 2)]))
  x
}
remark <- "cloudy|repeat"
wire <- escape(remark)
cat(wire, unescape(wire), sep = "\n")
```

    cloudy\F\repeat
    cloudy|repeat

``` r
stopifnot(unescape(wire) == remark)
```

{{% /lectures/code %}}

## Did you get it?

The standard says that a sender may not assume a message was received until an
**acknowledgement** comes back. That is a message too, a very short one.

    MSH|^~\&|EMR|HEART|LAB|HILL|
      202303250300||ACK^R01^ACK|
      C000981|T|2.5.1
    MSA|AA|L000417

`MSA` is the segment that answers. `AA` means accepted. Then comes
`L000417`, the number that the laboratory gave its
message, so that it knows which one is meant. `AE` means that something in the
message is wrong, and `AR` that it is rejected, for example because the receiver
does not take that version. Somebody at each end has to be named to read those.

Now let the reply get lost. To the laboratory, a lost message and a lost reply
look exactly alike, so the only safe thing is to send again (<a href="#fig-ack" class="quarto-xref">Figure 2</a>).

<figure id="fig-ack">
<img src="figures/fig-ack-1.svg" alt="Two columns, laboratory and clinic, read from top to bottom. The result, number L000417, goes to the clinic, which files it. The reply AA is lost on the way back. The laboratory sends the same result with the same number again. The clinic has seen the number, does not file it again, and replies AA, which arrives." loading="lazy">
<figcaption>Figure 2: A drawing of one lost reply. The clinic receives the same result twice and must notice.</figcaption>
</figure>

How often does that double a result? In a **simulation**, 1,000 invented results
go out and each reply has one chance in ten of getting lost, far worse than you
would want. One clinic files whatever arrives. Another first checks the
message's number.

{{% lectures/keynumber %}}
104
<!--slot-->

of 1,000 simulated results were filed more than once by the clinic that did not
check, although nothing went wrong except some replies.

{{% /lectures/keynumber %}}

About one in ten, as one would expect. The clinic that did not check now holds
1,113 entries for 1,000 results, and the
one that did holds 1,000. It still answers `AA` to every copy, or
the laboratory would go on sending.

The check works only if the copy carries the same number as the original. So the
records officer asks the laboratory's supplier whether a message sent again keeps
its number, and looks up whether our own computer checks it. Sending until
somebody says yes is safe when the receiver files by that number.

{{% lectures/takeaway %}}

With one reply in ten lost, the clinic that did not check message numbers filed
104 of 1,000 simulated results more than once. The clinic that checked
filed each once.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
More lost replies, and more careful replies
<!--slot-->

If each reply is lost with probability <span class="lc-nowrap">\(p\),</span> independently, then \(n\) results
bring on average this many extra copies:

$$n \times \frac{p}{1 - p}$$

{{% lectures/table %}}
<div class="table-scroll">

| Replies lost | Simulated | Formula |
|:-------------|----------:|--------:|
| 1 in 100     |       1.0 |     1.0 |
| 1 in 10      |      10.9 |    11.1 |
| 3 in 10      |      42.2 |    42.9 |

</div>
<!--slot-->
Extra copies for 100 results, average of 500 runs.
{{% /lectures/table %}}

The standard also has a two-step manner, called enhanced mode. A first reply
(`CA`, commit accept) says that the message is safely stored, and a later one
says what came of processing it. For keeping two systems exactly in step it
offers an optional count of the messages, and says that one reply for each
message cannot by itself rule out duplicates.

{{% lectures/code %}}

``` r
set.seed(2023)
rates <- c(0.01, 0.1, 0.3)
extra <- sapply(rates, function(p)
  mean(replicate(500, length(send_all(FALSE, lost = p)) - 100)))
data.frame(lost = rates, simulated = round(extra, 1),
           formula = round(100 * rates / (1 - rates), 1))
```

      lost simulated formula
    1 0.01       1.0     1.0
    2 0.10      10.9    11.1
    3 0.30      42.2    42.9

{{% /lectures/code %}}
{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
reply_header <- segment("MSH", "^~\\&", "EMR", "HEART", "LAB",
  "HILL", sent, "", "ACK^R01^ACK", "C000981", "T", "2.5.1")
reply_body <- segment("MSA", "AA", field(got, "MSH", 10))
reply <- paste(reply_header, reply_body, sep = "\r")
```

``` r
arrows <- data.frame(x = c(0, 1, 0, 1), xend = c(1, 0.5, 1, 0),
                     y = c(1, 2.5, 4, 5.5))
words <- data.frame(
  x = 0.5, y = c(0.65, 2.15, 3.65, 5.15, 1.45, 4.45, 4.85),
  text = c("result, number L000417", "reply: AA",
           "same result, same number", "reply: AA",
           "clinic files it", "number seen before:",
           "do not file again"))
words$y[6:7] <- c(4.4, 4.75)
ggplot() +
  annotate("segment", x = c(0, 1), y = 0.2, yend = 5.8,
           colour = "#dadbdb", linewidth = 1.5) +
  geom_segment(aes(x, y, xend = xend, yend = y), data = arrows,
               arrow = arrow(length = unit(0.12, "inches")),
               linewidth = 0.7, colour = "#0f7981") +
  geom_text(aes(x, y, label = text), data = words) +
  annotate("text", x = 0.47, y = 2.5, label = "\u00d7", size = 9,
           colour = "#8a4b00") +
  annotate("text", x = 0.4, y = 2.5, label = "lost", hjust = 1,
           colour = "#8a4b00") +
  annotate("text", x = c(0, 1), y = -0.15, fontface = "bold",
           label = c("Laboratory", "Clinic")) +
  scale_y_reverse() +
  coord_cartesian(xlim = c(-0.2, 1.2)) +
  theme(axis.text = element_blank(), axis.title = element_blank(),
        panel.grid.major = element_blank())
```

``` r
send_all <- function(check, n = 100, lost = 0.1) {
  filed <- character(0)
  for (id in sprintf("L%06d", 1:n)) {
    repeat {
      # The message arrives at the clinic.
      if (!(check && id %in% filed)) filed <- c(filed, id)
      # The clinic replies AA. Does the reply get through?
      if (runif(1) >= lost) break
    }
  }
  filed
}
set.seed(2023)
plain <- send_all(check = FALSE, n = 1000)
set.seed(2023) # the same replies get lost
checked <- send_all(check = TRUE, n = 1000)
doubled <- sum(table(plain) > 1)
c(without = length(plain), with = length(checked),
  doubled = doubled)
```

    without    with doubled 
       1113    1000     104 

{{% lectures/then %}}
More lost replies, and more careful replies
{{% /lectures/then %}}
{{% /lectures/code %}}

## Two hospitals, one field

The form is agreed, and yet every new connection between two hospitals takes
work. Most fields may be left empty, many lists of values are only suggestions, and a
site may add segments of its own, whose names start with `Z`. Two **invented**
hospitals, A and B, send us the same result. A writes it as we did. B has
habits, each of which can be defended from the standard. We run one reader on
both.

{{% lectures/table %}}
<div class="table-scroll">

| Our reader takes | From A          | From B                |
|:-----------------|:----------------|:----------------------|
| Value            | 233             | 233                   |
| Sex              | M               | 1                     |
| Test code        | 2093-3          | CHOL                  |
| Unit             | mg/dL           | nothing               |
| Patient's number | identity number | 4471, B's file number |

</div>
<!--slot-->
The same result from two invented hospitals.
{{% /lectures/table %}}

No program complains. B writes `1` for a man, uses a test code of
its own, leaves out the unit, and lists its own file number before the identity
number. Our reader takes the first number, and would search for him under the
wrong one. People who connect hospitals have a saying, whose author we do not know: if you
have seen one interface, you have seen one.

Real exchanges leak too. A study published in 2024 followed nine laboratory
tests, for a simulated patient, between two American health institutions.[^4]
In the receiving list of results, what had been sampled (blood, urine or other)
was missing every time, though a visit summary still had it. Units and usual
ranges disagreed, LOINC codes differed, and one side used two versions of HL7.

The remedy is dull. Each side writes down its version of the standard, a
description that HL7 calls a **message profile**. Ask for yours, and look in it
for the version, the fields that must be filled, the code lists, the units, what
happens on resending and who reads the errors.

People disagree about whether so much freedom is good. Some say that it is why
version 2 could be fitted into so many hospitals, and others that it is why each
connection is paid for again. Both can be right.

{{% lectures/code %}}

``` r
pid_b <- segment("PID", "1", "",
  paste0("4471^^^VALLEY~", number, "^^^GOV"), "",
  name, "", born, one$sex)
obx_b <- segment("OBX", "1", "NM", "CHOL^Cholesterol^L", "",
  one$chol, "", empty(4), "F")
result_b <- paste(c(msh, pid_b, obr, obx_b), collapse = "\r")

wanted <- function(x) {
  p <- read_message(x)
  c(value = field(p, "OBX", 5), sex = field(p, "PID", 8),
    test = field(p, "OBX", 3), unit = field(p, "OBX", 6),
    number = field(p, "PID", 3))
}
both <- cbind(A = wanted(result), B = wanted(result_b))
both
```

           A                  B     
    value  "233"              "233" 
    sex    "M"                "1"   
    test   "2093-3"           "CHOL"
    unit   "mg/dL"            NA    
    number "9900000000000017" "4471"

{{% /lectures/code %}}

## Not everything is news

A discharge letter is not news. A doctor writes it and signs it, and years later
somebody must be able to read what was signed.

For that HL7 has the **Clinical Document Architecture** (CDA), release 2 of
2005.[^5] A CDA document is written in XML (Extensible Markup Language), with
a label around each part. A header says whose it is and who signed, and the body
holds sections that a person can read. Its authors allow for grey zones, but say
that messages mostly pass and are gone, while documents are kept whole, signed
and readable by people. A message can carry one inside it.

Pictures travel by another standard, **DICOM** (Digital Imaging and
Communications in Medicine).[^6] An image file carries the patient's
identification along with the picture. DICOM also lets a scanner ask the
hospital system for its list of work, names included.

{{% lectures/table %}}
<div class="table-scroll">

| Parcel   | What it is             | Good for                       |
|----------|------------------------|--------------------------------|
| Message  | news of one event      | telling another system at once |
| Document | a whole signed text    | reading, keeping, proving      |
| Picture  | image plus who and how | scans and X-rays               |
| Service  | you ask, it answers    | fetching only what is needed   |

</div>
<!--slot-->
Four ways to send.
{{% /lectures/table %}}

## What the message cannot say

Now we can tell the doctor what passed in the night. The laboratory's computer
reported that a test had been done on this person and what it found, in an agreed
order with the punctuation announced at the start. Ours replied that it had the
report. Had the reply been lost, the same news would have come again under the
same number, and we would have filed it once.

It also left a name, a birth date and an identity number in our computer. A pile
of old messages needs the same care as a
[file of records](/lectures/interoperability/privacy/).

"So that is his cholesterol," says the doctor. "It is the cholesterol that the
laboratory filed under his number," says the records officer. If two tubes changed labels before the
analysis, the wrong value would arrive complete, be accepted and be filed once.
We cannot tell from the message whether the blood in the tube was his.

[^1]: Janosi A, Steinbrunn W, Pfisterer M, Detrano R (1989). *Heart
    Disease* &#91;Dataset&#93;. UCI Machine Learning Repository.
    <https://doi.org/10.24432/C52P4X>, CC BY 4.0. We use the widely shared
    `heart.csv` copy of the Cleveland records.

[^2]: Health Level Seven International (2007). *HL7 Messaging Standard,
    Version 2.5.1*: chapter 2 (control), chapter 3 (patient administration) and
    chapter 7 (observation reporting).
    <https://www.hl7.eu/HL7v2x/v251/std251/ch02.html>. HL7 and FHIR are
    trademarks of Health Level Seven International.

[^3]: This material contains content from LOINC (<https://loinc.org>). LOINC
    is copyright Regenstrief Institute, Inc. and the Logical Observation
    Identifiers Names and Codes (LOINC) Committee and is available at no cost
    under the license at <https://loinc.org/license>. LOINC is a registered
    United States trademark of Regenstrief Institute, Inc.

[^4]: Luu HS, Campbell WS, Cholan RA, et al. (2024). Analysis of laboratory
    data transmission between two healthcare institutions using a widely used
    point-to-point health information exchange platform: a case report. *JAMIA
    Open*. <https://doi.org/10.1093/jamiaopen/ooae032>

[^5]: Dolin RH, Alschuler L, Boyer S, et al. (2006). HL7 Clinical Document
    Architecture, Release 2. *Journal of the American Medical Informatics
    Association*. <https://doi.org/10.1197/jamia.M1888>

[^6]: Bidgood WD, Horii SC, Prior FW, Van Syckle DE (1997). Understanding
    and using DICOM, the data interchange standard for biomedical imaging.
    *Journal of the American Medical Informatics Association*.
    <https://doi.org/10.1136/jamia.1997.0040199>
