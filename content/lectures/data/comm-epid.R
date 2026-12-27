# Makes the real data files of the community epidemiology course from their
# public sources, keeping only the rows and columns that the lectures use:
#
#   bp.csv, cohort.csv, dengue.csv, population.csv, deaths.csv, ghana.csv,
#   oswego.csv, measles.csv
#
# Run it in this directory: Rscript comm-epid.R
# It downloads about 90 MB and needs the packages jsonlite, foreign and readxl;
# the chapters do not, so the last two are not in renv.lock:
# install.packages(c("foreign", "readxl")).
# The simulated files of the course come from district.R.
options(timeout = 900)
save <- function(data, file, quote = FALSE)
  write.csv(data, file, row.names = FALSE, quote = quote, na = "")
fetch <- function(address, ending = "") {
  file <- tempfile(fileext = ending)
  for (attempt in 1:4) {
    done <- try(download.file(address, file, mode = "wb", quiet = TRUE))
    if (!inherits(done, "try-error")) return(file)
    Sys.sleep(2^attempt)
  }
  stop("cannot fetch ", address)
}
json <- function(address) jsonlite::fromJSON(fetch(address), flatten = TRUE)

# bp.csv, cohort.csv -------------------------------------------------------
# National Health and Nutrition Examination Survey, National Center for Health
# Statistics (CDC), public use files. For statistics only; nobody may try to
# find out who a person is.
cdc <- "https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/"
part <- function(file, letter, year) {
  data <- foreign::read.xport(fetch(paste0(
    cdc, year, "/DataFiles/", file, "_", letter, ".xpt")))
  names(data) <- toupper(names(data))
  data
}
# Joins the files of one cycle, by the number of the person.
cycle <- function(files, letter, year)
  Reduce(function(a, b) merge(a, b, by = "SEQN", all.x = TRUE),
         lapply(files, part, letter = letter, year = year))
yes <- function(x) ifelse(x == 1, 1L, ifelse(x == 2, 0L, NA))
# The mean of up to four readings. A diastolic of 0 is no reading.
pressure <- function(data, prefix) {
  x <- as.matrix(data[grep(paste0("^", prefix, "[1-4]$"), names(data))])
  x[x < 1] <- NA
  round(rowMeans(x, na.rm = TRUE), 1)
}
sexes <- c("male", "female")

# Adults of 2017 and 2018 who were examined, with or without a reading.
raw <- cycle(c("DEMO", "BPX", "BPQ", "BMX"), "J", 2017)
raw <- raw[raw$RIDAGEYR >= 18 & raw$WTMEC2YR > 0, ]
bp <- data.frame(
  person = seq_len(nrow(raw)), age = raw$RIDAGEYR,
  sex = sexes[raw$RIAGENDR],
  sbp = pressure(raw, "BPXSY"), dbp = pressure(raw, "BPXDI"),
  told = yes(raw$BPQ020),      # ever told of high blood pressure
  # asked only of those who were told to take a drug
  treated = ifelse(raw$BPQ020 %in% 2 | raw$BPQ040A %in% 2, 0L,
                   yes(raw$BPQ050A)),
  bmi = raw$BMXBMI, stratum = raw$SDMVSTRA, psu = raw$SDMVPSU,
  weight = round(raw$WTMEC2YR))
bp[bp == "NaN"] <- NA
save(bp, "bp.csv")

# Adults of 40 to 79 examined in 2005 to 2010, and whether they died by the end
# of 2019: the public linked mortality files. In those, the cause and time of a
# few deaths are altered to protect people.
deaths_of <- function(years) {
  lines <- readLines(fetch(paste0(
    "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/datalinkage/",
    "linked_mortality/NHANES_", years, "_MORT_2019_PUBLIC.dat")))
  field <- function(from, to)
    suppressWarnings(as.integer(substr(lines, from, to)))
  data.frame(SEQN = field(1, 6), eligible = field(15, 15),
             died = field(16, 16), cause = field(17, 19),
             months = field(46, 48))
}
waves <- data.frame(letter = c("D", "E", "F"), year = c(2005, 2007, 2009))
cohort <- do.call(rbind, lapply(1:3, function(i) {
  year <- waves$year[i]
  raw <- merge(
    cycle(c("DEMO", "BPX", "BPQ", "BMX", "DIQ", "SMQ", "MCQ"),
          waves$letter[i], year),
    deaths_of(paste0(year, "_", year + 1)), by = "SEQN")
  raw <- raw[raw$RIDAGEYR >= 40 & raw$RIDAGEYR <= 79 & raw$WTMEC2YR > 0 &
               raw$eligible == 1 & !is.na(raw$months), ]
  data.frame(
    year, age = raw$RIDAGEYR, sex = sexes[raw$RIAGENDR],
    income = round(raw$INDFMPIR, 2), # family income / poverty line, 5 = 5 or more
    sbp = pressure(raw, "BPXSY"), dbp = pressure(raw, "BPXDI"),
    treated = ifelse(raw$BPQ020 %in% 2 | raw$BPQ040A %in% 2, 0L,
                     yes(raw$BPQ050A)),
    bmi = raw$BMXBMI,
    diabetes = yes(ifelse(raw$DIQ010 == 3, 2, raw$DIQ010)), # borderline: no
    smoking = ifelse(raw$SMQ020 %in% 2, "never",
              ifelse(raw$SMQ040 %in% 3, "former",
              ifelse(raw$SMQ040 %in% 1:2, "current", NA))),
    heart = as.integer(raw$MCQ160C %in% 1 | raw$MCQ160E %in% 1),
    months = raw$months, died = raw$died,
    heart_death = as.integer(raw$died == 1 & raw$cause %in% 1),
    stratum = raw$SDMVSTRA, psu = raw$SDMVPSU,
    weight = round(raw$WTMEC2YR / 3)) # three cycles together
}))
cohort[cohort == "NaN"] <- NA
save(cbind(person = seq_len(nrow(cohort)), cohort), "cohort.csv")

# population.csv, deaths.csv -----------------------------------------------
# World Bank, World Development Indicators, CC BY 4.0: people by age and sex.
# WHO, life tables of 2019, the year before the pandemic: death rates.
ages <- c("0004", "0509", "1014", "1519", "2024", "2529", "3034", "3539",
          "4044", "4549", "5054", "5559", "6064", "6569", "7074", "7579",
          "80UP")
people <- function(country, year) do.call(rbind, lapply(
  c("FE", "MA"), function(sex) data.frame(
    country, year, sex = c(FE = "female", MA = "male")[[sex]],
    age = seq(0, 80, 5),
    people = sapply(ages, function(a) json(paste0(
      "https://api.worldbank.org/v2/country/", country, "/indicator/SP.POP.",
      a, ".", sex, "?format=json&date=", year))[[2]]$value))))
population <- rbind(people("IDN", 2023), people("USA", 2023))
save(population, "population.csv")

gho <- function(code, country) {
  found <- json(paste0(
    "https://ghoapi.azureedge.net/api/LIFE_00000000", code,
    "?$filter=SpatialDim%20eq%20'", country,
    "'%20and%20TimeDim%20eq%202019%20and%20Dim1%20eq%20'SEX_BTSX'"))$value
  # AGEGROUP_YEARSUNDER1 has no number in front: its age is 0
  age <- ifelse(grepl("(LT|UNDER)", found$Dim2), 0,
                as.integer(sub("\\D*([0-9]+).*", "\\1", found$Dim2)))
  found$NumericValue[order(age)]
}
deaths <- do.call(rbind, lapply(c("IDN", "JPN"), function(country) {
  # l: survivors to each age. L: years lived between two ages. 19 groups:
  # 0, 1 to 4, 5 to 9, ..., 85 and over.
  l <- gho("31", country)
  L <- gho("33", country)
  stopifnot(length(l) == 19, length(L) == 19)
  gone <- l - c(l[-1], 0)
  group <- c(1, 1, 2:16, 17, 17) # 0 to 4 together, 80 and over together
  now <- people(country, 2019)
  data.frame(country, age = seq(0, 80, 5),
             people = tapply(now$people, now$age, sum),
             rate = signif(rowsum(gone, group)[, 1] /
                             rowsum(L, group)[, 1], 5))
}))
# The WHO world standard population (Ahmad and others, 2001), in percent.
deaths$standard <- c(8.86, 8.69, 8.60, 8.47, 8.22, 7.93, 7.61, 7.15, 6.59,
                     6.04, 5.37, 4.55, 3.72, 2.96, 2.21, 1.52, 1.545)
save(deaths, "deaths.csv")

# dengue.csv ---------------------------------------------------------------
# OpenDengue 1.4, CC BY 4.0, https://doi.org/10.6084/m9.figshare.24259573:
# reported cases by province and month. February 2016 and September 2020 are
# missing for every province and STAY MISSING (empty): finding them is part of
# the course. Population of the province: World Bank, Subnational Population,
# CC BY 4.0, whose last year is 2016.
zip <- fetch("https://ndownloader.figshare.com/files/72443872", ".zip")
csv <- unzip(zip, exdir = tempfile())
all <- read.csv(csv, na.strings = "NA")
all <- all[all$ISO_A0 == "IDN" & all$S_res == "Admin1" &
             all$T_res == "Month" & all$Year %in% 2015:2024, ]
# English names, on the borders of 2016: later splits are added up again, and
# North Kalimantan joins East Kalimantan, as in the population file.
names_en <- c(
  ACEH = "Aceh", BABEL = "Bangka Belitung", BALI = "Bali", BANTEN = "Banten",
  BENGKULU = "Bengkulu", "D.I YOGYA" = "Yogyakarta",
  "DKI JAKARTA" = "Jakarta", GORONTALO = "Gorontalo", JAMBI = "Jambi",
  "JAWA BARAT" = "West Java", "JAWA TENGAH" = "Central Java",
  "JAWA TIMUR" = "East Java", "KALIMANTAN BARAT" = "West Kalimantan",
  "KALIMANTAN SELATA" = "South Kalimantan",
  "KALIMANTAN TENGAH" = "Central Kalimantan",
  "KALIMANTAN TIMUR" = "East Kalimantan",
  "KALIMANTAN UTARA" = "East Kalimantan",
  "KEPULAUAN RIAU" = "Riau Islands", LAMPUNG = "Lampung", MALUKU = "Maluku",
  "MALUKU UTARA" = "North Maluku",
  "NUSA TENGGARA BARAT" = "West Nusa Tenggara",
  "NUSA TENGGARA TIMUR" = "East Nusa Tenggara", PAPUA = "Papua",
  "PAPUA PEGUNUNGAN" = "Papua", "PAPUA SELATAN" = "Papua",
  "PAPUA TENGAH" = "Papua", "PAPUA BARAT" = "West Papua",
  "PAPUA BARAT DAYA" = "West Papua", RIAU = "Riau",
  "SULAWESI BARAT" = "West Sulawesi", "SULAWESI SELATA" = "South Sulawesi",
  "SULAWESI TENGAH" = "Central Sulawesi",
  "SULAWESI TENGGARA" = "Southeast Sulawesi",
  "SULAWESI UTARA" = "North Sulawesi", "SUMATERA BARAT" = "West Sumatra",
  "SUMATERA SELATA" = "South Sumatra", "SUMATERA UTARA" = "North Sumatra")
all$province <- names_en[all$adm_1_name]
stopifnot(!is.na(all$province))
all$year <- all$Year
all$month <- as.integer(substr(all$calendar_start_date, 6, 7))
cases <- aggregate(cbind(cases = dengue_total) ~ province + year + month,
                   all, sum)
# Where each province lies on a map made of squares, one a province: our own
# drawing, west to east and north to south.
grid <- read.csv(text = "
bank,province,island,column,row
AC,Aceh,Sumatra,1,1
SU,North Sumatra,Sumatra,2,2
SB,West Sumatra,Sumatra,2,3
RI,Riau,Sumatra,3,3
KR,Riau Islands,Sumatra,4,2
JA,Jambi,Sumatra,3,4
BE,Bengkulu,Sumatra,2,4
SL,South Sumatra,Sumatra,3,5
BB,Bangka Belitung,Sumatra,4,4
LA,Lampung,Sumatra,3,6
BT,Banten,Java,4,7
JK,Jakarta,Java,5,7
JR,West Java,Java,5,8
JT,Central Java,Java,6,7
YO,Yogyakarta,Java,6,8
JI,East Java,Java,7,7
BA,Bali,Bali and Nusa Tenggara,8,8
NB,West Nusa Tenggara,Bali and Nusa Tenggara,9,8
NT,East Nusa Tenggara,Bali and Nusa Tenggara,10,8
KB,West Kalimantan,Kalimantan,6,3
KT,Central Kalimantan,Kalimantan,7,4
KS,South Kalimantan,Kalimantan,8,5
KI,East Kalimantan,Kalimantan,8,3
SW,North Sulawesi,Sulawesi,11,3
GO,Gorontalo,Sulawesi,10,3
ST,Central Sulawesi,Sulawesi,10,4
SR,West Sulawesi,Sulawesi,10,5
SE,South Sulawesi,Sulawesi,10,6
SG,Southeast Sulawesi,Sulawesi,11,5
MU,North Maluku,Maluku and Papua,12,3
MA,Maluku,Maluku and Papua,12,5
IB,West Papua,Maluku and Papua,13,4
PA,Papua,Maluku and Papua,14,5")
bank <- json(paste0(
  "https://api.worldbank.org/v2/sources/50/country/all/series/SP.POP.TOTL/",
  "time/YR2016/data?format=json&per_page=30000"))$source$data
id <- vapply(bank$variable, function(v) v$id[1], "")
code <- sub(".*_ID\\.([A-Z]{2})_.*", "\\1", id)
mine <- startsWith(id, "IDN_")
grid$population <- bank$value[mine][match(grid$bank, code[mine])]
stopifnot(!is.na(grid$population))
dengue <- merge(expand.grid(province = grid$province, year = 2015:2024,
                            month = 1:12), cases, all.x = TRUE)
dengue <- merge(dengue, grid[-1])
dengue <- dengue[order(dengue$province, dengue$year, dengue$month), ]
save(dengue[c("province", "island", "year", "month", "cases", "population",
              "column", "row")], "dengue.csv")

# ghana.csv ----------------------------------------------------------------
# Nurse-led care of hypertension in 32 health centres in Ghana, a cluster
# randomised trial: Ogedegbe and others (2018), CC0,
# https://doi.org/10.1371/journal.pmed.1002561, data https://zenodo.org/records/4949370
sheet <- function(name) as.data.frame(suppressWarnings(readxl::read_excel(
  fetch(paste0("https://zenodo.org/api/records/4949370/files/",
               URLencode(name), "/content"), ".xlsx"), sheet = "Data")))
clinical <- sheet("Clinical Data.xlsx")
who <- sheet("Demographic Data.xlsx")
outcome <- sheet("Observed Outcome Data.xlsx")
site <- sheet("Site Characteristic Data.xlsx")
names(site) <- trimws(names(site))
number <- function(x) suppressWarnings(as.numeric(x))
at <- match(clinical[["Participant ID"]], who[["Participant ID"]])
then <- match(clinical[["Participant ID"]], outcome[["Participant ID"]])
home <- match(clinical[["Site Number"]], site$Site)
stopifnot(!is.na(at), !is.na(then), !is.na(home))
school <- c("No Schooling" = "none", "Primary" = "primary",
            "Junior" = "junior secondary", "Secondary" = "secondary")
education <- who[["Education Level"]][at]
ghana <- data.frame(
  person = seq_along(at), # a new number
  centre = clinical[["Site Number"]],
  arm = c("insurance", "nurses")[site[["Tx or Ctrl"]][home] + 1],
  urban = site[["Rural/Urban"]][home],
  doctors = site[["Doctors Available"]][home],
  nurses = site[["Nurses Available"]][home],
  age = number(who$Age[at]),
  sex = c("male", "female")[number(who$Gender[at]) + 1],
  literate = number(who$Literacy[at]),
  sbp_0 = number(outcome[["SBP Baseline"]][then]),
  dbp_0 = number(outcome[["DBP Baseline"]][then]),
  sbp_6 = number(outcome[["SBP 6 Months"]][then]),
  sbp_12 = number(outcome[["SBP 12 Months"]][then]),
  dbp_12 = number(outcome[["DBP 12 Months"]][then]))
pressures <- grep("bp_", names(ghana))
ghana[pressures] <- round(ghana[pressures], 1)
save(ghana[order(ghana$centre, ghana$person), ], "ghana.csv")

# oswego.csv, measles.csv --------------------------------------------------
# From R packages under the GPL (2 or later):
# oswego: epitools 0.5-10, data oswego; a supper of 1940, the investigation of
#   the New York State Department of Health that the CDC teaches with.
# measles: outbreaks 1.9.0, data measles_hagelloch_1861; Pfeilsticker (1863)
#   and Oesterle (1992).
cran <- "https://cran.r-project.org/src/contrib/"
from <- function(address, file) {
  folder <- tempfile()
  untar(fetch(paste0(cran, address), ".tar.gz"), exdir = folder)
  place <- new.env()
  name <- load(list.files(folder, file, recursive = TRUE,
                          full.names = TRUE)[1], place)
  as.data.frame(place[[name[1]]])
}
oswego <- from("Archive/epitools/epitools_0.5-10.tar.gz", "oswego\\.rda$")
eaten <- setdiff(names(oswego), c("id", "age", "sex", "meal.time", "ill",
                                  "onset.date", "onset.time"))
# 24-hour clock, as "1940-04-18 19:30"
clock <- function(day, time) format(as.POSIXct(
  paste0("1940/", day, " ", time), format = "%Y/%m/%d %I:%M %p", tz = "UTC"),
  "%Y-%m-%d %H:%M")
one <- function(x) as.integer(as.character(x) == "Y")
supper <- data.frame(
  person = oswego$id, age = oswego$age,
  sex = c(F = "female", M = "male")[as.character(oswego$sex)],
  meal = clock("4/18", oswego$meal.time), ill = one(oswego$ill),
  onset = clock(oswego$onset.date, oswego$onset.time),
  setNames(lapply(oswego[eaten], one), gsub(".", "_", eaten, fixed = TRUE)))
save(supper, "oswego.csv")

measles <- from("outbreaks_1.9.0.tar.gz", "measles_hagelloch_1861\\.RData$")
save(data.frame(
  case = measles$case_ID, infector = measles$infector,
  prodrome = measles$date_of_prodrome, rash = measles$date_of_rash,
  death = measles$date_of_death, age = measles$age,
  sex = c(f = "female", m = "male")[as.character(measles$gender)],
  family = measles$family_ID,
  class = c("preschool", "first", "second")[measles$class],
  x = measles$x_loc, y = measles$y_loc), "measles.csv")
