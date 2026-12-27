# Makes the files of the course on interoperability that come from others:
#
#   terms.csv, bundle.json
#
# Run it in this directory: Rscript standards.R
# It asks a public terminology server, tx.fhir.org, which HL7 International
# runs, and downloads a sample of Synthea. Both change: the versions we got are
# in the column "version" and below.
library(jsonlite)
fetch <- function(address) {
  file <- tempfile()
  for (attempt in 1:4) {
    done <- try(download.file(address, file, mode = "wb", quiet = TRUE,
      headers = c(Accept = "application/fhir+json, */*")), silent = TRUE)
    if (!inherits(done, "try-error")) return(file)
    Sys.sleep(2^attempt)
  }
  stop("cannot fetch ", address)
}
server <- "https://tx.fhir.org/r4/CodeSystem/"
url_of <- c(snomed = "http://snomed.info/sct", loinc = "http://loinc.org",
            icd10 = "http://hl7.org/fhir/sid/icd-10",
            ucum = "http://unitsofmeasure.org")
ask <- function(what, ...) {
  q <- c(...)
  fromJSON(fetch(paste0(server, what, "?", paste0(names(q), "=",
    vapply(q, URLencode, "", reserved = TRUE), collapse = "&"))),
    simplifyVector = FALSE)$parameter
}

# terms.csv: the codes that the course uses ----------------------------------
# SNOMED CT: a code, and the nearest wider concepts THAT ARE IN THIS LIST; the
# steps between are left out, so this small tree is ours, not SNOMED's. The
# server confirms each link.
wider <- c(
  "64572001" = "", "49601007" = "64572001", "56265001" = "49601007",
  "414545008" = "56265001", "414024009" = "56265001",
  "53741008" = "414024009", "22298006" = "414545008",
  "57054005" = "22298006", "401303003" = "57054005", "1755008" = "22298006",
  "194828000" = "414545008 29857009", "233819005" = "194828000",
  "4557003" = "194828000", "429559004" = "194828000",
  "371807002" = "194828000", "29857009" = "", "274668005" = "29857009",
  "84114007" = "56265001", "55827005" = "56265001",
  "38341003" = "49601007", "59621000" = "38341003", "73211009" = "64572001",
  "44054006" = "73211009", "35489007" = "64572001",
  "14189004" = "64572001", "38362002" = "64572001", "84387000" = "",
  "62315008" = "", "266897007" = "", "77176002" = "", "8517006" = "",
  "266919005" = "")
loinc <- c("2093-3", "14647-2", "2085-9", "14646-4", "2089-1", "22748-8",
  "18262-6", "13457-7", "2571-8", "14927-8", "1558-6", "14771-0", "2345-7",
  "14749-6", "4548-4", "59261-8", "2160-0", "14682-9", "718-7", "85354-9",
  "8480-6", "8462-4", "8867-4", "8302-2", "29463-7", "44249-1", "44250-9",
  "44261-6")
icd10 <- c("I20.9", "I21", "I21.9", "I25.1", "I25.9", "I10", "I51.9",
  "R07.4", "Z82.4", "A09", "A97", "B05", "E11", "F32")
ucum <- c("mg/dL", "mmol/L", "mm[Hg]", "/min", "umol/L", "g/dL", "%",
          "mmol/mol", "cm", "kg", "a")
parts <- c("COMPONENT", "PROPERTY", "TIME_ASPCT", "SYSTEM", "SCALE_TYP",
           "METHOD_TYP")
look <- function(system, code) {
  p <- ask("$lookup", system = url_of[[system]], code = code)
  value <- function(name) {
    for (x in p) if (x$name == name) return(x$valueString)
    ""
  }
  property <- function(name) {
    for (x in p) if (x$name == "property" && x$part[[1]]$valueCode == name)
      for (y in x$part) if (y$name == "description") return(y$valueString)
    ""
  }
  d <- data.frame(system, code, display = value("display"),
                  version = sub(".*/", "", value("version")),
                  parent = if (system == "snomed") wider[[code]] else "")
  d[c("component", "property", "timing", "specimen", "scale", "method")] <- if (system == "loinc")
    lapply(parts, property) else ""
  d
}
terms <- do.call(rbind, c(
  lapply(names(wider), look, system = "snomed"),
  lapply(loinc, look, system = "loinc"),
  lapply(icd10, look, system = "icd10"),
  lapply(ucum, look, system = "ucum")))
for (code in names(wider)) for (up in strsplit(wider[[code]], " ")[[1]]) {
  answer <- ask("$subsumes", system = url_of[["snomed"]], codeA = up,
                codeB = code)[[1]]$valueCode
  if (answer != "subsumes") stop(code, " is not a kind of ", up)
}
write.csv(terms, "terms.csv", row.names = FALSE, na = "")

# bundle.json: one patient who does not exist --------------------------------
# Synthea (Walonoski and others, 2018, https://doi.org/10.1093/jamia/ocx079),
# Apache License 2.0, the FHIR sample of 18 December 2026. We keep a few
# resources of one patient and drop the narrative, the extensions, the address
# and the identifiers that a reader does not need.
sample_file <- fetch(paste0("https://synthetichealth.github.io/",
  "synthea-sample-data/downloads/latest/",
  "synthea_sample_data_fhir_latest.zip"))
inside <- unzip(sample_file, list = TRUE)$Name
one <- unzip(sample_file, grep("^Agustin437_Bauch723", inside, value = TRUE),
             exdir = tempdir())
bundle <- fromJSON(one, simplifyVector = FALSE)
type <- vapply(bundle$entry, function(e) e$resource$resourceType, "")
code <- vapply(bundle$entry, function(e) {
  x <- if (e$resource$resourceType == "MedicationRequest")
    e$resource$medicationCodeableConcept else e$resource$code
  if (is.null(x$coding)) "" else x$coding[[1]]$code
}, "")
latest <- function(i, k) tail(i, k)
keep <- c(which(type == "Patient"),
  which(type == "Condition" & code %in% c("59621000", "414545008")),
  latest(which(type == "Observation" & code == "85354-9"), 3),
  latest(which(type == "Observation" & code == "2093-3"), 2),
  latest(which(type == "MedicationRequest"), 1))
visits <- unique(unlist(lapply(bundle$entry[keep], function(e)
  e$resource$encounter$reference)))
full <- vapply(bundle$entry, function(e) e$fullUrl, "")
keep <- sort(c(keep, which(full %in% visits)))
bundle$entry <- lapply(bundle$entry[keep], function(e) {
  r <- e$resource
  r[c("text", "extension", "address", "telecom", "communication",
      "multipleBirthBoolean", "participant", "serviceProvider", "location",
      "requester")] <- NULL
  if (r$resourceType == "Patient") r$identifier <- r$identifier[1]
  list(fullUrl = e$fullUrl, resource = r)
})
bundle$type <- "collection"
write_json(bundle, "bundle.json", auto_unbox = TRUE, pretty = 1)
