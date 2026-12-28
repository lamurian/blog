# Makes the REAL files of the course on digital health:
#
#   online.csv, connect.csv, breaches.csv
#
# Fetched in December 2026. Run it in this directory: Rscript sources.R
library(jsonlite)
save <- function(data, file)
  write.csv(data, file, row.names = FALSE, quote = FALSE, na = "")

# online.csv: what people in Europe do online for their health --------------
# Eurostat, table isoc_ci_ac_i, share of all people aged 16 to 74 who did it in
# the last three months. Reuse with the source named (CC BY 4.0).
groups <- c(IND_TOTAL = "everybody", I0_2 = "low education",
            I3_4 = "middle education", I5_8 = "high education",
            Y16_24 = "16 to 24", Y25_54 = "25 to 54", Y55_64 = "55 to 64",
            Y65_74 = "65 to 74")
asked <- c(I_IUAPR = "record", I_IHIF = "information", I_IUOHC = "service")
one <- function(activity, group, year) {
  d <- fromJSON(paste0("https://ec.europa.eu/eurostat/api/dissemination/",
    "statistics/1.0/data/isoc_ci_ac_i?format=JSON&unit=PC_IND&indic_is=",
    activity, "&ind_type=", group, "&time=", year), simplifyVector = FALSE)
  geo <- d$dimension$geo$category
  at <- as.character(unlist(geo$index))
  value <- vapply(at, function(i)
    if (is.null(d$value[[i]])) NA_real_ else d$value[[i]], 0)
  data.frame(code = names(geo$index),
             country = unlist(geo$label[names(geo$index)]), year,
             group = groups[[group]], what = asked[[activity]], value)
}
all <- expand.grid(a = names(asked), g = names(groups), y = c(2020, 2022),
                   stringsAsFactors = FALSE)
long <- do.call(rbind, Map(one, all$a, all$g, all$y))
long <- long[!is.na(long$value), ]
wide <- reshape(long, idvar = c("code", "country", "year", "group"),
                timevar = "what", direction = "wide")
names(wide) <- sub("value.", "", names(wide), fixed = TRUE)
wide <- wide[!grepl("^EU2[78]_2007|^EU28|^EU15|^EA", wide$code), ]
wide$country[wide$code == "EU27_2020"] <- "European Union"
wide$code[wide$code == "EU27_2020"] <- "EU"
wide$country <- gsub(",.*| \\(.*|[*]", "", wide$country)
wide$country[wide$code == "TR"] <- "Turkiye"
wide <- wide[order(wide$code, wide$year, match(wide$group, groups)), ]
save(wide, "online.csv")

# connect.csv: power and networks by country --------------------------------
# World Bank, World Development Indicators, CC BY 4.0.
wdi <- c(internet = "IT.NET.USER.ZS", electricity = "EG.ELC.ACCS.ZS",
         mobile = "IT.CEL.SETS.P2")
countries <- unique(read.csv("../../data/spending.csv")[c("code", "country")])
parts <- lapply(names(wdi), function(n) {
  d <- fromJSON(paste0("https://api.worldbank.org/v2/country/all/indicator/",
    wdi[[n]], "?date=2015:2022&per_page=5000&format=json"))[[2]]
  setNames(data.frame(d$countryiso3code, as.integer(d$date),
                      round(d$value, 1)), c("code", "year", n))
})
connect <- merge(countries, Reduce(function(a, b) merge(a, b, all = TRUE),
                                   parts))
connect <- connect[order(connect$code, connect$year), ]
connect$country <- gsub(",.*", "", connect$country)
save(connect, "connect.csv")

# breaches.csv: health records that got out in the United States -------------
# Office for Civil Rights, US Department of Health and Human Services: every
# reported breach of 500 or more people. US government data, through
# https://datahub.io/core/us-health-data-breaches. We leave out the names of the
# organisations, their states and the descriptions.
b <- read.csv(paste0("https://datahub.io/core/us-health-data-breaches/_r/-/",
                     "data/breaches.csv"))
b$year <- as.integer(substr(b$submission_date, 1, 4))
b <- b[b$year %in% 2010:2023 & !is.na(b$individuals_affected), ]
kind <- function(x) ifelse(grepl("Hacking", x), "hacking",
  ifelse(grepl("Theft|Loss", x), "theft or loss",
  ifelse(grepl("Unauthorized", x), "wrong eyes", "other")))
place <- function(x) ifelse(grepl("Server", x), "server",
  ifelse(grepl("Email", x), "email",
  ifelse(grepl("Laptop|Portable|Desktop", x), "computer or device",
  ifelse(grepl("Paper", x), "paper", "other"))))
holder <- c("Healthcare Provider" = "care provider",
            "Health Plan" = "insurer", "Business Associate" = "supplier")
b <- data.frame(year = b$year, kind = kind(b$breach_type),
                place = place(b$breach_location),
                holder = ifelse(b$entity_type %in% names(holder),
                                holder[b$entity_type], "other"),
                people = b$individuals_affected)
b <- b[order(b$year, b$kind, b$place, b$holder, b$people), ]
save(b, "breaches.csv")
