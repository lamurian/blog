# Makes the real data files of the courses on time series, causal inference
# and Bayesian statistics from their public sources, keeping only the rows and
# columns that the lectures use:
#
#   climate.csv, weekly-deaths.csv, chicago.csv,
#   tobacco.csv, donors.csv, jobs.csv, vitamin-a.csv
#
# Run it in this directory: Rscript courses.R
save <- function(data, file)
  write.csv(data, file, row.names = FALSE, quote = FALSE, na = "")
fetch <- function(address) {
  file <- tempfile()
  for (attempt in 1:4) {
    done <- try(download.file(address, file, mode = "wb", quiet = TRUE))
    if (!inherits(done, "try-error")) return(file)
    Sys.sleep(2^attempt)
  }
  stop("cannot fetch ", address)
}

# climate.csv --------------------------------------------------------------
# Rain and temperature by month in the 33 provinces of dengue.csv, 2014 to
# 2024, at one point in each: its largest city. NASA Langley Research Center,
# Prediction Of Worldwide Energy Resources (POWER) project, from the MERRA-2
# reanalysis: a weather model fed with observations, not a rain gauge.
# nino is the Oceanic Nino Index of the NOAA Climate Prediction Center: how
# much warmer than usual the central Pacific was, over three months centred
# on the month, in degrees Celsius.
points <- read.csv(text = "province,lat,lon
Aceh,5.55,95.32
Bali,-8.65,115.22
Bangka Belitung,-2.13,106.11
Banten,-6.18,106.63
Bengkulu,-3.80,102.27
Central Java,-6.97,110.42
Central Kalimantan,-2.21,113.92
Central Sulawesi,-0.90,119.87
East Java,-7.26,112.75
East Kalimantan,-0.50,117.15
East Nusa Tenggara,-10.18,123.61
Gorontalo,0.54,123.06
Jakarta,-6.21,106.85
Jambi,-1.61,103.61
Lampung,-5.43,105.26
Maluku,-3.70,128.18
North Maluku,0.79,127.38
North Sulawesi,1.49,124.84
North Sumatra,3.59,98.67
Papua,-2.53,140.72
Riau,0.51,101.45
Riau Islands,1.05,104.03
South Kalimantan,-3.32,114.59
South Sulawesi,-5.14,119.42
South Sumatra,-2.98,104.76
Southeast Sulawesi,-3.99,122.51
West Java,-6.92,107.61
West Kalimantan,-0.02,109.34
West Nusa Tenggara,-8.58,116.10
West Papua,-0.86,131.25
West Sulawesi,-2.68,118.89
West Sumatra,-0.95,100.35
Yogyakarta,-7.80,110.36")
years <- 2014:2024
weather <- function(lat, lon) {
  lines <- readLines(fetch(sprintf(paste0(
    "https://power.larc.nasa.gov/api/temporal/monthly/point?",
    "parameters=T2M,PRECTOTCORR&community=AG&longitude=%s&latitude=%s",
    "&start=%d&end=%d&format=CSV"), lon, lat, min(years), max(years))))
  wide <- read.csv(text = lines[-seq_len(grep("END HEADER", lines))],
                   na.strings = "-999")
  # one row per parameter and year, the months in columns 3 to 14
  long <- function(name) {
    part <- wide[wide$PARAMETER == name, ]
    stopifnot(identical(as.integer(part$YEAR), years))
    as.vector(t(part[3:14]))
  }
  data.frame(year = rep(years, each = 12), month = 1:12,
             rain = long("PRECTOTCORR"), temperature = long("T2M"))
}
climate <- do.call(rbind, lapply(seq_len(nrow(points)), function(i)
  cbind(province = points$province[i],
        weather(points$lat[i], points$lon[i]))))
oni <- read.table(fetch(paste0("https://www.cpc.ncep.noaa.gov/data/",
                               "indices/oni.ascii.txt")), header = TRUE)
seasons <- c("DJF", "JFM", "FMA", "MAM", "AMJ", "MJJ",
             "JJA", "JAS", "ASO", "SON", "OND", "NDJ")
climate$nino <- oni$ANOM[match(
  paste(climate$year, climate$month),
  paste(oni$YR, match(oni$SEAS, seasons)))]
stopifnot(!anyNA(climate))
save(climate, "climate.csv")

# weekly-deaths.csv --------------------------------------------------------
# Deaths in the United States by week and cause: final counts to 2019,
# provisional ones after, as of 27 September 2023. National Center for Health
# Statistics (CDC), public domain. data.cdc.gov, 3yf8-kanr and muzy-jte6.
cdc <- function(table) read.csv(fetch(paste0(
  "https://data.cdc.gov/resource/", table, ".csv?$limit=1000",
  "&jurisdiction_of_occurrence=United%20States")))
early <- cdc("3yf8-kanr")
late <- cdc("muzy-jte6")
weeks <- rbind(
  data.frame(year = early$mmwryear, week = early$mmwrweek,
             ending = substr(early$weekendingdate, 1, 10),
             all = early$allcause,
             heart = early$diseases_of_heart_i00_i09,
             stroke = early$cerebrovascular_diseases,
             cancer = early$malignant_neoplasms_c00_c97,
             influenza = early$influenza_and_pneumonia_j10, covid = 0),
  data.frame(year = late$mmwryear, week = late$mmwrweek,
             ending = substr(late$week_ending_date, 1, 10),
             all = late$all_cause,
             heart = late$diseases_of_heart_i00_i09,
             stroke = late$cerebrovascular_diseases,
             cancer = late$malignant_neoplasms_c00_c97,
             influenza = late$influenza_and_pneumonia_j09_j18,
             covid = late$covid_19_u071_underlying_cause_of_death))
weeks <- weeks[order(weeks$ending), ]
stopifnot(diff(as.Date(weeks$ending)) == 7)
save(weeks, "weekly-deaths.csv")

# chicago.csv --------------------------------------------------------------
# Deaths and weather in Chicago for each day of 1987 to 2000, from the
# National Morbidity, Mortality, and Air Pollution Study: R package gamair
# 1.0-2 by Simon Wood, GPL (>= 2), after Peng and Welty (2004), R News 4(2).
# pm10 and ozone are differences from their usual level, as the source has
# them. Temperatures become degrees Celsius.
box <- tempfile()
untar(fetch(paste0("https://cran.r-project.org/src/contrib/",
                   "gamair_1.0-2.tar.gz")),
      files = "gamair/data/chicago.rda", exdir = box)
load(file.path(box, "gamair/data/chicago.rda"))
days <- as.Date("1987-01-01") + seq_len(nrow(chicago)) - 1
stopifnot(max(days) == as.Date("2000-12-31"))
save(data.frame(date = days, deaths = chicago$death,
                temperature = round((chicago$tmpd - 32) / 1.8, 1),
                pm10 = round(chicago$pm10median, 1),
                ozone = round(chicago$o3median, 1)), "chicago.csv")

# tobacco.csv --------------------------------------------------------------
# Packs of cigarettes sold per head, the average price of a pack and the
# state's tax on it (US dollars of the year), 1970 to 2019. The Tax Burden on
# Tobacco, Orzechowski and Walker, through the CDC (data.cdc.gov, 7nwe-3aj9),
# Open Data Commons Attribution License.
burden <- function(measure) {
  part <- read.csv(fetch(paste0(
    "https://data.cdc.gov/resource/7nwe-3aj9.csv?$limit=5000",
    "&$select=locationdesc,year,data_value&submeasuredesc=",
    URLencode(measure, reserved = TRUE))))
  setNames(part, c("state", "year", "value"))
}
sold <- burden("Cigarette Consumption (Pack Sales Per Capita)")
price <- burden("Average Cost per pack")
tax <- burden("State Tax per pack")
key <- function(d) paste(d$state, d$year)
tobacco <- data.frame(sold[c("state", "year")], packs = sold$value,
                      price = price$value[match(key(sold), key(price))],
                      tax = tax$value[match(key(sold), key(tax))])
tobacco <- tobacco[order(tobacco$state, tobacco$year), ]
stopifnot(nrow(tobacco) == 51 * 50, !anyNA(tobacco))
save(tobacco, "tobacco.csv")

# donors.csv, jobs.csv -----------------------------------------------------
# From the R package causaldata 0.1.4 by Nick Huntington-Klein and Malcolm
# Barrett, MIT licence, through the copies of Rdatasets.
causaldata <- function(name) read.csv(fetch(paste0(
  "https://vincentarelbundock.github.io/Rdatasets/csv/causaldata/",
  name, ".csv")))
# Share of people who sign up as organ donors when they get a driving licence.
# In July 2011 California began to demand a yes or a no.
# Kessler and Roth (2014), https://doi.org/10.3386/w20378
organ <- causaldata("organ_donations")
save(data.frame(state = organ$State, period = organ$Quarter_Num,
                quarter = sub("Q(.)(....)", "\\2 Q\\1", organ$Quarter),
                rate = organ$Rate), "donors.csv")
# The National Supported Work Demonstration, a trial of job training, in the
# selection of Dehejia and Wahba, and 15,992 people of a national survey (CPS)
# who were in no trial. Earnings in US dollars of 1982.
jobs <- rbind(cbind(source = "trial", causaldata("nsw_mixtape")),
              cbind(source = "survey", causaldata("cps_mixtape")))
save(data.frame(source = jobs$source, training = jobs$treat,
                age = jobs$age, school = jobs$educ, black = jobs$black,
                hispanic = jobs$hisp, married = jobs$marr,
                no_degree = jobs$nodegree, pay_74 = round(jobs$re74),
                pay_75 = round(jobs$re75), pay_78 = round(jobs$re78)),
     "jobs.csv")

# vitamin-a.csv ------------------------------------------------------------
# Children in 450 villages of Aceh, Indonesia, 1982 to 1983: whether their
# village was offered vitamin A, whether they received it, and how many died
# within a year. Sommer and Zeger (1991), Statistics in Medicine, 10(1),
# 45-52, https://doi.org/10.1002/sim.4780100110
save(data.frame(offered = c(0, 1, 1), received = c(0, 0, 1),
                children = c(11588, 2419, 9675),
                deaths = c(74, 34, 12)), "vitamin-a.csv")
