# Makes the real data files of the health economics course from their public
# sources, keeping only the columns that the lectures use:
#
#   spending.csv, lifetable.csv, meps.csv, kenya.csv
#
# Run it in this directory: Rscript health-econ.R
# It downloads about 160 MB and needs the packages jsonlite and haven; the
# chapters do not, so haven is not in renv.lock: install.packages("haven").
# eq5d.csv and unit-costs.csv were typed from the
# tables of the papers named in docs/lectures.md; trial.csv comes from trial.R.
options(timeout = 900)
save <- function(data, file, quote = FALSE)
  write.csv(data, file, row.names = FALSE, quote = quote, na = "")

# spending.csv -------------------------------------------------------------
# World Bank, World Development Indicators, CC BY 4.0.
indicators <- c(
  health_usd = "SH.XPD.CHEX.PC.CD", # health spending per person, US$
  health_ppp = "SH.XPD.CHEX.PP.CD", # the same, Int$ (PPP)
  health_gdp = "SH.XPD.CHEX.GD.ZS", # health spending, % of GDP
  oop = "SH.XPD.OOPC.CH.ZS",        # paid out of pocket, % of spending
  gdp_usd = "NY.GDP.PCAP.CD",       # GDP per person, US$
  gdp_ppp = "NY.GDP.PCAP.PP.CD",    # the same, Int$ (PPP)
  rate = "PA.NUS.FCRF",             # local currency per US$, market
  ppp = "PA.NUS.PPP",               # local currency per Int$
  cpi = "FP.CPI.TOTL",              # consumer prices, 2010 = 100
  life = "SP.DYN.LE00.IN")          # life expectancy at birth, years
api <- "https://api.worldbank.org/v2/country"
read <- function(address) jsonlite::fromJSON(address, flatten = TRUE)
world_bank <- function(name) {
  data <- read(paste0(api, "/all/indicator/", indicators[[name]],
                      "?date=2010:2023&per_page=20000&format=json"))[[2]]
  data <- data[c("countryiso3code", "date", "value")]
  # Groups of countries come without a code.
  setNames(data[data$countryiso3code != "", ], c("code", "year", name))
}
spending <- Reduce(function(a, b) merge(a, b, by = c("code", "year")),
                   lapply(names(indicators), world_bank))
# Regions and income groups are mixed in with the countries; leave them out.
countries <- read(paste0(api, "?per_page=400&format=json"))[[2]]
countries <- countries[c("id", "name", "region.value", "incomeLevel.value")]
names(countries) <- c("code", "country", "region", "income")
countries[] <- lapply(countries, trimws)
spending <- merge(countries[countries$region != "Aggregates", ], spending)
numbers <- names(indicators)
spending[numbers] <- lapply(spending[numbers], signif, digits = 6)
spending <- spending[!is.na(spending$health_usd), ]
spending <- spending[order(spending$code, spending$year), ]
save(spending[c("code", "country", "region", "income", "year", numbers)],
     "spending.csv", quote = 1:4)

# lifetable.csv ------------------------------------------------------------
# WHO, life tables, Indonesia 2019: the year before the pandemic. m is the
# death rate per person-year between two ages.
gho <- read(paste0(
  "https://ghoapi.azureedge.net/api/LIFE_0000000029?$filter=SpatialDim",
  "%20eq%20'IDN'%20and%20TimeDim%20eq%202019"))$value
life <- data.frame(sex = gho$Dim1, group = gho$Dim2, m = gho$NumericValue)
life$age <- as.integer(sub("AGEGROUP_YEARS([0-9]+).*", "\\1", life$group))
life$sex <- c(SEX_BTSX = "both", SEX_FMLE = "female",
              SEX_MLE = "male")[life$sex]
life$m <- signif(life$m, 5)
life <- life[order(life$sex, life$age), c("sex", "age", "m")]
save(life, "lifetable.csv")

# meps.csv -----------------------------------------------------------------
# Medical Expenditure Panel Survey, 2022 full year file (HC-243), Agency for
# Healthcare Research and Quality. For statistical use only; nobody may try to
# find out who a person is.
dir <- tempfile()
dir.create(dir)
fetch <- function(address, file) {
  file <- file.path(dir, file)
  download.file(address, file, mode = "wb", quiet = TRUE)
  file
}
unzip(fetch("https://meps.ahrq.gov/data_files/pufs/h243/h243dta.zip",
            "h243.zip"), exdir = dir)
raw <- haven::zap_labels(haven::read_dta(file.path(dir, "h243.dta")))
get <- function(name) as.numeric(raw[[name]])
blank <- function(x) ifelse(x < 0, NA, x) # negative codes mean no answer
yes <- function(x) ifelse(x == 1, 1, ifelse(x == 2, 0, NA))
meps <- data.frame(
  age = blank(get("AGE22X")),
  sex = 2 - get("SEX"),                      # 1 male, 0 female
  insurance = c("private", "public", "none")[get("INSCOV22")],
  poverty = get("POVCAT22"),                 # 1 poor to 5 high income
  health = blank(get("RTHLTH53")),           # 1 excellent to 5 poor
  heart = yes(get("CHDDX")),                 # told: coronary heart disease
  spending = get("TOTEXP22"),
  paid = get("TOTSLF22"),
  visits = get("OBTOTV22"),
  admissions = get("IPDIS22"),
  weight = round(get("PERWT22F")))
save(meps[meps$weight > 0, ], "meps.csv")

# kenya.csv ----------------------------------------------------------------
# Kenya Household Health Expenditure and Utilisation Survey 2013, as prepared
# by Njagi, Arsenijevic and Groot, CC0, https://doi.org/10.34894/XSS05Q.
# Yearly amounts, turned from shillings into US$ at the market rate of 2013.
raw <- haven::zap_labels(haven::read_dta(
  fetch("https://dataverse.nl/api/access/datafile/95846", "kenya.dta")))
raw <- raw[raw$year == 2013, ]
kes <- spending$rate[spending$code == "KEN" & spending$year == 2013]
usd <- function(x) round(x / kes, 1)
kenya <- data.frame(
  urban = as.integer(raw$residence == 1),
  insured = raw$insurance_status,
  chronic = raw$chronic_illness,
  adults = round(raw$HH_equisize, 2),        # size in equivalent adults
  food = usd(raw$food_exp),
  total = usd(raw$tot_Householdexp),         # food and all else, health too
  health = usd(raw$Total_OOP),               # paid out of pocket
  weight = round(raw$PopWgt, 1))
save(kenya, "kenya.csv")
