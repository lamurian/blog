---
title: Ask Politely
description: >-
  Another hospital wants a patient's last three blood pressures, and only those.
  We write the question as an address, put it to a toy server, and find out what
  can go wrong with the answer, the line, and two people saving at once.
date: 2023-04-22T00:00:00.000Z
weight: 80
tags:
  - fhir
  - interoperability
  - r
params:
  kind: lecture
---


"Give me the last three blood pressures of this patient." The doctor on duty in
another town is asking about somebody in our folder who has
[fallen ill there](/lectures/interoperability/information/), and you, new at our
heart clinic, are holding the telephone.

The patient is the first row of the folder, one of 303 people examined at the
Cleveland Clinic in the 1980s. Only the telephone call is made up.

Our folder holds one blood pressure for him, 145, with no date.
Had it held a dozen, somebody would read them out and somebody else would write
down 154 for 145.

Our doctor would rather their computer simply sent ours that sentence. It would
arrive perfectly, and ours could do nothing with it. "Last",
"pressure" and "this patient" each need somebody who already knows what was
meant. A computer needs a question in a fixed form, which records cut into
[small pieces](/lectures/interoperability/resources/), called **resources**,
make possible.

To practise we borrow the practice clinic, a **simulated** clinic of
2,500 patients with high blood pressure,
26,090 visits three months apart, one pressure at each. Nobody in
it exists. We make up the dates, from 15 January 2020, and take each number
to be the upper of the usual two, the **systolic** pressure. We follow patient
7, who has 12 of them.

<figure id="fig-seven">
<img src="figures/fig-seven-1.svg" alt="Blood pressure of a simulated patient over 12 visits from 2020 to 2022, moving between 125 and 148 mm Hg. The newest three, drawn as triangles with their values, are 134, 140, 147." loading="lazy">
<figcaption>Figure 1: Simulated patient 7, dates made up: 12 pressures on file, and the question wants the newest three.</figcaption>
</figure>
{{% lectures/code %}}

``` r
heart <- read.csv("../../data/heart.csv")
heart$trestbps[1]
```

    [1] 145

``` r
clinic <- read.csv("../../data/clinic.csv")   # simulated patients
nrow(clinic)
```

    [1] 26090

``` r
length(unique(clinic$patient))
```

    [1] 2500

``` r
day <- seq(as.Date("2020-01-15"), by = "3 months",
           length.out = 12)                  # dates made up by us
shelf <- data.frame(
  id = seq_len(nrow(clinic)), patient = clinic$patient,
  date = day[clinic$visit + 1], pressure = clinic$pressure,
  version = 1, label = "")
seven <- subset(shelf, patient == 7)
nrow(seven)
```

    [1] 12

``` r
library(ggplot2)
seven$kind <- ifelse(seq_len(nrow(seven)) > nrow(seven) - 3,
                     "newest three", "older")
newest <- subset(seven, kind == "newest three")
ggplot(seven, aes(date, pressure)) +
  geom_line(colour = "#dadbdb") +
  geom_point(aes(shape = kind, colour = kind), size = 3) +
  geom_text(data = newest, aes(label = pressure), vjust = -1) +
  scale_colour_manual(values = c("#8a4b00", "#0f7981"),
                      breaks = c("newest three", "older")) +
  scale_shape_manual(values = c(17, 16),
                     breaks = c("newest three", "older")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.18))) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(x = NULL, y = "Pressure (mm Hg)",
       colour = NULL, shape = NULL)
```

{{% /lectures/code %}}

## An address can be a question

A library hands you a request slip with boxes for author, title and year. Nobody
at the desk has to understand your sentence, because the boxes say what you want.

A computer that keeps records and answers requests is called a **server**, and
the one that asks is its **client**. **FHIR** (Fast Healthcare Interoperability
Resources), the standard for those pieces, says in its release 4 (2019) how to
write the slip as an address.[^1] Here is our
question, one box to a line. In use it is one long line, written by a program.

    GET /Observation
      ?subject=Patient/7
      &code=http://loinc.org|8480-6
      &_sort=-date
      &_count=3

Our server is a toy of a few dozen lines of R, with no network. It turns a
simulated pressure into an **observation**, the resource for one measured fact,
when somebody asks.

{{% lectures/deeper %}}
The whole toy server
<!--slot-->

Two helpers turn a line of the clinic's table into an observation and back. The
third function is the server. It does four things, and it is a toy: no
passwords, one kind of record, and no checking of what it is sent.

{{% lectures/code %}}

``` r
observation <- function(r) {          # one line of the shelf
  list(resourceType = "Observation",
       id = as.character(r$id),
       meta = list(versionId = as.character(r$version)),
       status = "final",
       code = list(coding = list(list(
         system = "http://loinc.org", code = "8480-6"))),
       subject = list(reference = paste0("Patient/", r$patient)),
       effectiveDateTime = format(r$date),
       valueQuantity = list(value = r$pressure, unit = "mm[Hg]",
         system = "http://unitsofmeasure.org", code = "mm[Hg]"))
}
line_of <- function(o) data.frame(    # and back again
  patient = as.integer(sub("Patient/", "", o$subject$reference)),
  date = as.Date(o$effectiveDateTime),
  pressure = o$valueQuantity$value)
reply <- function(status, body = NULL) {
  list(status = status, body = body)
}

server <- function(verb, address, body = NULL,
                   if_match = NULL, if_none_exist = NULL) {
  path <- sub("[?].*", "", address)
  query <- sub("^[^?]*[?]?", "", address)
  pairs <- strsplit(strsplit(query, "&")[[1]], "=")
  q <- setNames(lapply(pairs, `[`, 2), lapply(pairs, `[`, 1))
  row <- match(sub(".*/", "", path), shelf$id)
  if (verb == "PUT") {                              # update
    if (is.na(row)) return(reply(405))
    now <- sprintf('W/"%s"', shelf$version[row])
    if (!is.null(if_match) && if_match != now) return(reply(412))
    shelf[row, c("patient", "date", "pressure")] <<- line_of(body)
    shelf$version[row] <<- shelf$version[row] + 1
    return(reply(200))
  }
  if (verb == "POST") {                             # create
    if (!is.null(if_none_exist)) {
      seen <- sum(shelf$label == sub(".*=", "", if_none_exist))
      if (seen == 1) return(reply(200))
      if (seen > 1) return(reply(412))
    }
    label <- c(body$identifier[[1]]$value, "")[1]
    shelf <<- rbind(shelf, cbind(id = max(shelf$id) + 1,
      line_of(body), version = 1, label = label))
    return(reply(201))
  }
  if (path != "/Observation") {                     # read
    if (is.na(row)) return(reply(404))
    return(reply(200, observation(shelf[row, ])))
  }
  known <- c("subject", "code", "_sort", "_count", "_page")
  q <- q[names(q) %in% known]   # what it does not know, it drops
  found <- shelf                                    # search
  if (!is.null(q$subject))
    found <- found[paste0("Patient/", found$patient) ==
                     q$subject, ]
  if (!is.null(q$code) && q$code != "http://loinc.org|8480-6")
    found <- found[0, ]
  if (identical(q$`_sort`, "-date"))
    found <- found[order(found$date, decreasing = TRUE), ]
  size <- min(as.integer(c(q$`_count`, 50)[1]), 50)
  page <- as.integer(c(q$`_page`, 1)[1])
  here <- which(ceiling(seq_len(nrow(found)) / size) == page)
  link <- function(rel, p) {
    said <- q[names(q) != "_page"]
    said <- c(sprintf("%s=%s", names(said), unlist(said)),
              paste0("_page=", p))
    list(relation = rel,
         url = paste0(path, "?", paste(said, collapse = "&")))
  }
  answer <- list(resourceType = "Bundle", type = "searchset",
                 total = nrow(found),
                 link = list(link("self", page)))
  if (page * size < nrow(found))
    answer$link[[2]] <- link("next", page + 1)
  if (length(here))
    answer$entry <- lapply(here, function(i)
      list(resource = observation(found[i, ])))
  reply(200, answer)
}
```

{{% /lectures/code %}}
{{% /lectures/deeper %}}

Now read the slip from the top.

{{% lectures/walkthrough id="1" %}}
What does this address ask for?
<!--slot-->

1.  `GET` means show me, change nothing. `/Observation` names the kind of piece.
    So far, that is every one there is.

    26,090 observations

2.  `subject=Patient/7` says whom it is about. A `?` opens the conditions and each
    `&` adds one.

    12 observations

3.  `code=` says what was measured, as a list, a bar and then the code. This one
    is systolic pressure in **LOINC** (Logical Observation Identifiers Names and
    Codes), a list for tests and measurements.[^2] Our toy holds nothing else.

    12 observations

4.  `_sort=-date` sorts by date, and the minus puts the newest first.

5.  `_count=3` asks for three at a time.

    147, 140, 134 mm Hg

{{% lectures/result %}}

The newest three are 147, 140 and 134 mm Hg, from
15 October 2022 back to 15 April 2022.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
how_many <- function(address) server("GET", address)$body$total
everything <- how_many("/Observation")
one_patient <- how_many("/Observation?subject=Patient/7")
one_code <- how_many(sub("&_sort.*", "", question))
answer <- server("GET", question)$body
values <- sapply(answer$entry,
                 function(e) e$resource$valueQuantity$value)
dates <- sapply(answer$entry,
                function(e) e$resource$effectiveDateTime)
c(everything, one_patient, one_code, answer$total)
```

    [1] 26090    12    12    12

``` r
values
```

    [1] 147 140 134

``` r
dates
```

    [1] "2022-10-15" "2022-07-15" "2022-04-15"

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

We asked for three, and the same answer says there are 12 in all.
`_count` is the size of a
page, not a limit on the answer. To get exactly three, sort newest first, take
the first page, and follow its link to the next only if the server gave fewer
than three. Then stop.

Now drop one letter and write `subjet` for `subject`. Our toy skips a condition
it does not know, as FHIR advises servers to. It reports success and offers
26,090 observations, everybody's. A program that shows the first
page under patient 7's name shows pressures of
3 strangers. A server is also meant
to send back the address as it understood it,[^3] and ours came back with no
patient in it.

{{% lectures/takeaway %}}

With one letter wrong, the server reported success and offered 26,090
observations for a question about the 12 of one patient. Only the
address it sent back showed why.

{{% /lectures/takeaway %}}
{{% lectures/deeper %}}
Asking for the last three by name
<!--slot-->

Release 4 also has an operation made for this wish, `$lastn`, still marked for
trial use: `/Observation/$lastn` with `patient`, `code` or `category`, and
`max=3`. It returns the newest few for each kind of measurement, and it may
return more than `max` when two share the same moment. A server need not offer
it.

The header that asks a server to refuse unknown conditions is
`Prefer: handling=strict`. Sorting is something servers *should* honour, and the
`self` link of the answer shows whether it did. `Bundle.total`, the count of all
matches, is optional, so do not build a program that dies without it.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
code <- "http://loinc.org|8480-6"
question <- paste0("/Observation?subject=Patient/7&code=", code,
                   "&_sort=-date&_count=3")
```

{{% lectures/then %}}
The whole toy server
{{% /lectures/then %}}
{{% lectures/then %}}
What does this address ask for?
{{% /lectures/then %}}

``` r
typo <- server("GET", sub("subject", "subjet", question))$body
typo$total
```

    [1] 26090

``` r
typo$link[[1]]$url   # what the server says it was asked
```

    [1] "/Observation?code=http://loinc.org|8480-6&_sort=-date&_count=3&_page=1"

``` r
whose <- sapply(typo$entry,
                function(e) e$resource$subject$reference)
whose
```

    [1] "Patient/1" "Patient/2" "Patient/3"

{{% /lectures/code %}}

## Four things to say, and what comes back

They may also want to send a reading, or correct one of ours. A client may **read** one piece by its number, **search** by conditions, **create**
a new piece or **update** one by replacing it. Every reply starts with a number,
the **status**.

{{% lectures/table %}}
<div class="table-scroll">

| You say              | Status | Meaning                 |
|:---------------------|-------:|:------------------------|
| Read number 76       |    200 | Here it is              |
| Read number 999999   |    404 | Nothing at this address |
| Search, nothing fits |    200 | I looked: empty list    |
| Create this one      |    201 | Filed, newly numbered   |
| Replace number 76    |    200 | Replaced                |
| Replace an old copy  |    412 | Changed since: not done |

</div>
<!--slot-->
What our toy server answered.
{{% /lectures/table %}}

The third line is often misread. A search that finds nothing has not failed. The
server looked, and reports an empty list with a 200, which means that all went
well. A 404 says there is nothing at that address. A program that treats a 404
as an empty list may report no allergies when it never managed to look.

A 201 means something new exists. A 412 means you set a condition, it did not
hold, and nothing changed. Some servers say 409, "conflict", instead.

{{% lectures/deeper %}}
More answers you will meet
<!--slot-->

A **400** says the request could not be understood. **401** asks you to say who
you are. **403** means the server understood and refuses. **405** says this is
not done here: our toy gives it for an update of a number that does not exist.
**410** means the piece was deleted, which is not the same as never having been
there, if the server keeps track. **422** says the piece was read and breaks a
rule of the server. A good server explains itself in a small resource called an
OperationOutcome.

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
untouched <- shelf
target <- "/Observation/76"           # the newest of patient 7
read_ok <- server("GET", target)
read_no <- server("GET", "/Observation/999999")$status
search_no <- server("GET", "/Observation?subject=Patient/9999")
new <- observation(data.frame(id = 0, version = 1, patient = 7,
  date = as.Date("2023-01-15"), pressure = 138))
new$id <- new$meta <- NULL            # the server will number it
new$identifier <- list(list(value = "7-2023-01-15"))
made <- server("POST", "/Observation", new)$status
done <- server("PUT", target, read_ok$body)$status
late <- server("PUT", target, read_ok$body,
               if_match = 'W/"0"')$status
c(read_ok$status, read_no, search_no$status, made, done, late)
```

    [1] 200 404 200 201 200 412

``` r
shelf <- untouched                    # put the shelf back
```

{{% /lectures/code %}}

## The line was cut. Did it arrive?

A nurse at a health post, invented for this page, sends a new pressure for
patient 7. The line drops before the reply comes. From the nurse's chair there is
no telling a lost request from a lost reply.

So the nurse does what everybody does, and sends again until something answers.
We try that with 1,000 readings, over a line that loses one reply in ten, a rate
we made up.

{{% lectures/keynumber %}}
120
<!--slot-->

extra copies on file after sending 1,000 readings until each was answered, in
our simulation.

{{% /lectures/keynumber %}}

Now try the same stubbornness with an update.

"Number 76 is 137", said three times, gets 200 each time and
adds 0 records. Replacing puts the same thing in the same place.
Creating makes a new place every time.

So a create needs a way to recognise itself. The sender labels the reading
before the first attempt and asks the server to file it only if it has none with
this label. FHIR calls it **conditional create**, and on a match the server
files nothing and answers 200. With the same lost replies, the extra copies
numbered 0.

Release 4 marks this for trial use, so before relying on it, look in the server's
**capability statement**, its description of itself, to see whether it is there.
Each reading also needs a label of its own. The second of two that share one is
dropped with a cheerful 200.

{{% lectures/deeper %}}
The rules behind repeating
<!--slot-->

The label goes in the resource as an `identifier`, and the condition in a header
of the request, `If-None-Exist: identifier=...`. If several records already
match, the server answers 412, because the condition was not sharp enough.

The web's own rules call a method **idempotent** when doing it twice is meant to
have the effect of doing it once. Reading and `PUT` are, `POST` is not.[^4]
The content stays the same after a repeated update, though a server that keeps
versions may still count each one.

The version helps here too. Repeat a version-checked update whose reply was
lost, and you get a 412. Read the record, and find your own change already
there.

Acknowledgements in the older message standard meet the same problem from
another side
([A Message at Three in the Morning](/lectures/interoperability/messages/)).

{{% /lectures/deeper %}}
{{% lectures/code %}}

``` r
send <- function(n, named, lost = 0.1) {
  before <- shelf
  for (i in seq_len(n)) {
    reading <- new
    reading$identifier[[1]]$value <- paste0("sent-", i)
    rule <- if (named) paste0("identifier=sent-", i)
    repeat {
      server("POST", "/Observation", reading,
             if_none_exist = rule)
      if (runif(1) > lost) break      # the reply got through
    }
  }
  extra <- nrow(shelf) - nrow(before) - n
  shelf <<- before                    # put the shelf back
  extra
}
set.seed(80)
plain <- send(1000, named = FALSE)
set.seed(80)
named <- send(1000, named = TRUE)
c(plain = plain, named = named)
```

    plain named 
      120     0 

``` r
same <- server("GET", target)$body
same$valueQuantity$value <- 137
repeats <- sapply(1:3, function(i)
  server("PUT", target, same)$status)
repeats
```

    [1] 200 200 200

``` r
added <- nrow(shelf) - nrow(untouched)
added
```

    [1] 0

``` r
shelf <- untouched                    # put the shelf back
```

{{% /lectures/code %}}

## Two people, one record

Patient 7's newest record, 147 on 15 October 2022, is wrong twice
over, in a mistake that we invent. The pressure was 137, and it was taken on the
14th. A nurse knows about the number, and our records officer, who minds the clinic's files, knows about the date. Each opens the record, mends one thing
and saves.

{{% lectures/walkthrough id="2" %}}
What happens to the first correction?
<!--slot-->

1.  Both read the record.

    147 mm Hg, 15 October 2022

2.  The nurse changes the number and saves. The reply is 200.

    137 mm Hg, 15 October 2022

3.  The officer changes the date and saves their copy, which still has the old
    number. The reply is 200.

    147 mm Hg, 14 October 2022

{{% lectures/result %}}

The nurse's correction is gone, and both were told that it went well.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
nurse <- server("GET", target)$body
officer <- server("GET", target)$body
nurse$valueQuantity$value <- 137            # mends the number
officer$effectiveDateTime <- "2022-10-14"   # mends the date
first <- server("PUT", target, nurse)$status
second <- server("PUT", target, officer)$status
left <- server("GET", target)$body
c(first, second)
```

    [1] 200 200

``` r
c(left$valueQuantity$value, left$effectiveDateTime)
```

    [1] "147"        "2022-10-14"

``` r
shelf <- untouched                    # put the shelf back
```

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

An update replaces the whole record, so the second copy brought the old number
back. This is a **lost update**. The cure is to number each saved state, its
**version**, and to ask for a replacement only if the record is still version 1.

<figure id="fig-clash">
<img src="figures/fig-clash-1.svg" alt="A grid of the server record at three moments, from top to bottom. Without the check it goes from 147 on 15 October to 137 on 15 October to 147 on 14 October, and the new number is lost. With the check the records officer is first refused, reads again, and the record ends at 137 on 14 October with both corrections." loading="lazy">
<figcaption>Figure 2: The same two corrections, without and with a check of the version. Simulated record, invented mistake.</figcaption>
</figure>

With the check the nurse gets 200 and the officer
412. They read again, see 137, change the date and save, and
this time the reply is 200, as <a href="#fig-clash" class="quarto-xref">Figure 2</a> shows. The refusal shows the system working.
FHIR sends the version in a header, a line that travels with the request, called
`If-Match`.

FHIR lets each server decide whether to refuse an update that names no version,
and people disagree about it. Insisting protects corrections, and it shuts out
older senders.

{{% lectures/code %}}

``` r
etag <- function(o) sprintf('W/"%s"', o$meta$versionId)
nurse_2 <- server("PUT", target, nurse, if_match = etag(nurse))
officer_2 <- server("PUT", target, officer,
                    if_match = etag(officer))
officer <- server("GET", target)$body       # read again
officer$effectiveDateTime <- "2022-10-14"
officer_3 <- server("PUT", target, officer,
                    if_match = etag(officer))
both <- server("GET", target)$body
c(nurse_2$status, officer_2$status, officer_3$status)
```

    [1] 200 412 200

``` r
c(both$valueQuantity$value, both$effectiveDateTime)
```

    [1] "137"        "2022-10-14"

``` r
shelf <- untouched                    # put the shelf back
```

``` r
show <- function(v, d) {
  paste0(v, " mm Hg\n", sub(" 2022", "", day_of(d)))
}
steps <- c("Both read", "Nurse\nsaves", "Officer\nsaves")
ways <- c("No check", "Version check")
grid <- expand.grid(step = factor(steps, rev(steps)),
                    way = factor(ways, ways))
start <- show(values[1], dates[1])
mid <- show(nurse$valueQuantity$value, dates[1])
grid$text <- c(
  start, mid,
  paste0(show(left$valueQuantity$value, left$effectiveDateTime),
         "\nnumber lost"),
  start, mid,
  paste0(show(both$valueQuantity$value, both$effectiveDateTime),
         "\nboth kept"))
grid$bad <- grepl("lost", grid$text)
ggplot(grid, aes(way, step)) +
  geom_tile(aes(fill = bad), colour = "white", linewidth = 2) +
  geom_text(aes(label = text), lineheight = 1) +
  scale_fill_manual(values = c("#e6efef", "#f0d6b0"),
                    guide = "none") +
  scale_x_discrete(position = "top") +
  labs(x = NULL, y = NULL) +
  theme(panel.grid.major = element_blank())
```

{{% /lectures/code %}}

## Fifty at a time

The statistician, who always asks what a count rests on, now needs every
pressure in the clinic. The server will not hand them over in
one piece, which would keep everybody else waiting. It sends a
**page**, here of up to 50, with a link to the next. Use that link as it comes,
since only the server knows what is inside it.

{{% lectures/walkthrough id="3" %}}
How many requests carry the whole clinic home?
<!--slot-->

1.  For every pressure, page after page, divide and round up.

    26,090 / 50 = 522 requests

2.  Or patient by patient. Nobody has more than 12, so one page each.

    2,500 requests

{{% lectures/result %}}

The clinic needs at least 522 requests, one after another. Patient 7
needed one.

{{% /lectures/result %}}
{{% lectures/code %}}

``` r
per_page <- 50
paged <- ceiling(everything / per_page)
patients <- length(unique(shelf$patient))
most <- max(table(shelf$patient))
c(paged, patients, most)
```

    [1]  522 2500   12

{{% /lectures/code %}}
{{% /lectures/walkthrough %}}

For everybody at once there is **bulk export**, described in a separate guide
from Health Level Seven (version 2.0.0, 2021).[^5]
The client orders all patients' data. The server answers 202,
"accepted", with an address to ask whether it is ready, and then offers files
with one record to a line.

<figure id="fig-ways">
<img src="figures/fig-ways-1.svg" alt="Four ways of asking on a scale that grows tenfold at each step. Last three of one patient: 1 request. Bulk export of all patients: at least 3. All pressures in pages of 50: 522. Patient by patient: 2,500." loading="lazy">
<figcaption>Figure 3: Requests needed, for the simulated clinic. Bulk export is the least it can be: order, ask, fetch one file.</figcaption>
</figure>

A whole clinic is also worth stealing, so ask only for what the question needs.
A server must limit a bulk export to what the client may see. Addresses with patient numbers also land in the server's log, its
diary of requests, which needs guarding like the records.

{{% lectures/code %}}

``` r
ways <- data.frame(
  way = c("One patient,\nlast three", "Everybody,\nbulk export",
          "Everybody,\npages of 50", "Everybody,\nby patient"),
  n = c(1, 3, paged, patients))
ways$way <- factor(ways$way, rev(ways$way))
ways$text <- c("1", "3 or more", num(paged), num(patients))
ggplot(ways, aes(n, way)) +
  geom_segment(aes(x = 1, xend = n, yend = way),
               colour = "#dadbdb", linewidth = 2) +
  geom_point(size = 3.5) +
  geom_text(aes(label = text), hjust = 0, nudge_x = 0.15) +
  scale_x_log10(limits = c(1, 60000),
                breaks = c(1, 10, 100, 1000),
                labels = c("1", "10", "100", "1,000")) +
  labs(x = "Requests", y = NULL)
```

{{% /lectures/code %}}

## A program that plugs in

The doctor would like a small program that draws pressures, written once for
every record system. **SMART on FHIR** is a set of rules for that, and SMART stands
for Substitutable Medical Applications and Reusable Technologies.[^6] The
record system opens the app and tells it which patient is on screen. The app gets a pass, limited to what was approved, and
asks with addresses like ours. Its authors showed prototypes with several vendors
in 2014, and wrote in 2016 that they had not yet run them in real clinical work.
Who is given a pass is part of
[deciding who may open a record](/lectures/interoperability/access/).

## Empty, and correct

One last call. The other town's system takes our kind of question and replies
200. The answer is a **bundle**, an envelope for a list of resources, and here is
its start.

    {
      "resourceType": "Bundle",
      "type": "searchset",
      "total": 0
    }

"So nobody has ever taken patient 7's blood pressure," says the doctor, about a
patient with 12 of them.

We staged this by asking our toy for a code that it does not use, that of a blood
pressure **panel**, which is one observation holding the upper and lower numbers.
FHIR's own rules for vital signs, the basic measurements such as pulse and
pressure, file blood pressure that way, and our toy took a shortcut.[^7] So
on a server that keeps those rules the same thing happens the other way round. Ask it
for the systolic code, as we did all chapter, and it finds nothing,
because `code` looks only at the outside. A condition called `combo-code` looks
inside too.

Before believing an empty answer, then, we check what the server says it was
asked, whether the patient number is one of theirs, and how they file what we
want. Our toy has no passwords and only the failures we gave it. Its patients
are simulated, and say nothing about blood pressure or its treatment.

The doctor is ready to report that there are no pressures. The records officer
reads aloud the line of the reply where the server has written back the question
as it understood it. It names the patient, 7, and the code of the panel,
85354-9. Our toy files its 12 pressures for that patient under
8480-6, which nobody had asked for.

{{% lectures/code %}}

``` r
panel <- paste0("/Observation?subject=Patient/7",
                "&code=http://loinc.org|85354-9")
none <- server("GET", panel)$body
```

{{% /lectures/code %}}

[^1]: Health Level Seven International (2019). FHIR Release 4 (version
    4.0.1), RESTful API. <https://hl7.org/fhir/R4/http.html>

[^2]: This material contains content from LOINC (<https://loinc.org>). LOINC
    is copyright Regenstrief Institute, Inc. and the Logical Observation
    Identifiers Names and Codes (LOINC) Committee and is available at no cost
    under the license at <https://loinc.org/license>. LOINC is a registered
    United States trademark of Regenstrief Institute, Inc.

[^3]: Health Level Seven International (2019). FHIR Release 4 (version
    4.0.1), Search. <https://hl7.org/fhir/R4/search.html>

[^4]: Fielding R, Nottingham M, Reschke J (2022). HTTP Semantics. *RFC 9110*,
    section 9.2.2. <https://doi.org/10.17487/RFC9110>

[^5]: Health Level Seven International (2021). Bulk Data Access
    Implementation Guide, version 2.0.0, Export.
    <https://hl7.org/fhir/uv/bulkdata/STU2/export.html>

[^6]: Mandel JC, Kreda DA, Mandl KD, Kohane IS, Ramoni RB (2016). SMART on
    FHIR: a standards-based, interoperable apps platform for electronic health
    records. *Journal of the American Medical Informatics Association*, 23(5),
    899-908. <https://doi.org/10.1093/jamia/ocv189>

[^7]: Health Level Seven International (2019). FHIR Release 4 (version
    4.0.1), Vital Signs profile.
    <https://hl7.org/fhir/R4/observation-vitalsigns.html>
