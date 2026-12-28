# Makes the REAL files of the course on health systems:
#
#   systems.csv, scotland.csv
#
# Fetched in December 2026. Run it in this directory: Rscript sources.R
library(jsonlite)
save <- function(data, file)
  write.csv(data, file, row.names = FALSE, na = "", quote = TRUE)

# systems.csv: countries by year, World Bank, CC BY 4.0 --------------------
wdi <- c(people = "SP.POP.TOTL", old = "SP.POP.65UP.TO.ZS",
  doctors = "SH.MED.PHYS.ZS", nurses = "SH.MED.NUMW.P3",
  beds = "SH.MED.BEDS.ZS", vaccinated = "SH.IMM.IDPT",
  births = "SH.STA.BRTC.ZS", tuberculosis = "SH.TBS.CURE.ZS",
  sanitation = "SH.STA.BASS.ZS", child = "SH.DYN.MORT",
  mother = "SH.STA.MMRT", early = "SH.DYN.NCOM.ZS",
  public_gdp = "SH.XPD.GHED.GD.ZS", external = "SH.XPD.EHEX.CH.ZS")
countries <- unique(read.csv("../../data/spending.csv")[
  c("code", "country", "region", "income")])
fetch <- function(name) {
  url <- paste0("https://api.worldbank.org/v2/country/all/indicator/",
    wdi[[name]], "?date=2000:2023&per_page=8000&format=json")
  for (try in 1:5) {
    d <- tryCatch(fromJSON(url)[[2]], error = function(e) NULL)
    if (is.data.frame(d)) break
    Sys.sleep(3)
  }
  stopifnot(is.data.frame(d))
  d <- d[d$countryiso3code %in% countries$code, ] # no regions
  setNames(data.frame(d$countryiso3code, as.integer(d$date),
                      signif(d$value, 5)), c("code", "year", name))
}
all <- Reduce(function(a, b) merge(a, b, all = TRUE),
              lapply(names(wdi), fetch))
systems <- merge(countries, all)
systems <- systems[order(systems$code, systems$year), ]
save(systems, "systems.csv")

# scotland.csv: deaths caused only by alcohol, registered each year ---------
# Office for National Statistics, Alcohol-specific deaths in the UK, 2021,
# Table 1. Open Government Licence v3.0. Rates per 100,000, age-standardised.
book <- tempfile(fileext = ".xlsx")
download.file(paste0("https://www.ons.gov.uk/file?uri=",
  "/peoplepopulationandcommunity/healthandsocialcare/causesofdeath/",
  "datasets/alcoholspecificdeathsintheukmaindataset/current/",
  "alcoholspecificdeaths2021.xlsx"), book, mode = "wb", quiet = TRUE)
folder <- tempfile()
unzip(book, exdir = folder)
part <- function(p) {
  file <- file.path(folder, p)
  x <- rawToChar(readBin(file, "raw", file.size(file)))
  Encoding(x) <- "UTF-8"
  x
}
found <- function(pattern, x) regmatches(x, gregexpr(pattern, x, perl = TRUE))[[1]]
strip <- function(x) gsub("<[^>]+>", "", x)
words <- strip(found("(?s)<si>.*?</si>", part("xl/sharedStrings.xml")))
shared <- function(name) {
  sheets <- found("<sheet [^>]*>", part("xl/workbook.xml"))
  id <- sub('.*r:id="([^"]+)".*', "\\1", sheets[grepl(paste0('"', name, '"'), sheets)])
  links <- found("<Relationship [^>]*>", part("xl/_rels/workbook.xml.rels"))
  at <- links[grepl(paste0('Id="', id, '"'), links)]
  paste0("xl/", sub("^/xl/", "", sub('.*Target="([^"]+)".*', "\\1", at)))
}
rows <- found("(?s)<row .*?</row>", part(shared("Table 1")))
cell <- function(x) {
  v <- strip(regmatches(x, regexpr("<v>.*?</v>", x, perl = TRUE)))
  if (!length(v)) return(NA)
  if (grepl(' t="s"', x)) words[as.integer(v) + 1] else v
}
table <- do.call(rbind, lapply(rows, function(r) {
  cells <- found("<c .*?(</c>|/>)", r)
  v <- vapply(cells, function(x) as.character(cell(x)), "")
  if (length(v) >= 8) v[1:8]
}))
deaths <- data.frame(place = table[, 2], sex = table[, 3], year = table[, 4],
                     deaths = table[, 5], rate = table[, 6],
                     low = table[, 7], high = table[, 8])
deaths <- deaths[deaths$sex == "Persons" &
                   deaths$place %in% c("Scotland", "England", "Wales"), -2]
deaths[-1] <- lapply(deaths[-1], as.numeric)
deaths <- deaths[order(deaths$place, deaths$year), ]
stopifnot(nrow(deaths) == 63)
save(deaths, "scotland.csv")
