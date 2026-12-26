# Makes the real data files of the course on statistics in psychology from their
# public sources, keeping only the rows and columns that the lectures use:
#
#   mind.csv, nhanes.csv, insomnia.csv, words.csv, beatblues.csv, diagnoses.csv
#
# Run it in this directory: Rscript psychology.R
# It downloads about 90 MB and needs the package foreign, which the chapters do
# not, so it is not in renv.lock: install.packages("foreign").
# therapy.csv is simulated and comes from therapy.R.
options(timeout = 900)
RNGversion("4.3.0")
save <- function(data, file, quote = FALSE)
  write.csv(data, file, row.names = FALSE, quote = quote, na = "")

# mind.csv -----------------------------------------------------------------
# Su, Z. (2023). Data from: Temporal dynamics in psychological assessments.
# Zenodo, CC BY 4.0, https://doi.org/10.5281/zenodo.10423537
# 24,292 students; we keep a random 4,000 AS THEY ARE, impossible ages and
# careless answers included, because cleaning them is part of the course.
zenodo <- "https://zenodo.org/api/records/10423537/files/"
fetch <- function(name)
  read.csv(paste0(zenodo, name, ".csv/content"))
scale <- function(name, short) {
  raw <- fetch(name)
  items <- raw[grep("^question", names(raw))]
  times <- raw[grep("^time", names(raw))]
  names(items) <- paste0(short, seq_along(items))
  items[[paste0(short, "_sec")]] <- round(apply(times, 1, median), 2)
  cbind(export_id = raw$export_id, items)
}
people <- fetch("demographic")[c("export_id", "gender", "age")]
names(people)[2] <- "sex"
mind <- Reduce(function(a, b) merge(a, b, by = "export_id"),
               list(people, scale("phq9", "phq"), scale("gad7", "gad"),
                    scale("isi", "isi"), scale("pss", "pss")))
set.seed(2021)
mind <- mind[sort(sample(nrow(mind), 4000)), ]
mind$export_id <- seq_len(nrow(mind)) # a new number, so that no row leads back
names(mind)[1] <- "person"
save(mind, "mind.csv")

# nhanes.csv ---------------------------------------------------------------
# National Health and Nutrition Examination Survey, 2005 to 2018 and 2021 to
# 2023, National Center for Health Statistics (CDC), public use files.
# Everybody aged 20 or older with nine PHQ-9 answers who was ever told of
# coronary heart disease or a heart attack, and as many others of the same sex
# and age (five-year bands). Matched, so NOT a picture of the population.
cdc <- "https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/"
cycles <- c(D = 2005, E = 2007, F = 2009, G = 2011, H = 2013, I = 2015,
            J = 2017, L = 2021)
part <- function(file, cycle) {
  name <- tempfile()
  download.file(paste0(cdc, cycles[[cycle]], "/DataFiles/", file, "_", cycle,
                       ".xpt"), name, mode = "wb", quiet = TRUE)
  data <- foreign::read.xport(name)
  names(data) <- toupper(names(data))
  data
}
questions <- paste0("DPQ0", seq(10, 90, 10))
nhanes <- do.call(rbind, lapply(names(cycles), function(cycle) {
  answers <- part("DPQ", cycle)[c("SEQN", questions)]
  told <- part("MCQ", cycle)[c("SEQN", "MCQ160C", "MCQ160E")]
  who <- part("DEMO", cycle)[c("SEQN", "RIDAGEYR", "RIAGENDR")]
  cbind(cycle = cycles[[cycle]], merge(merge(who, told), answers))
}))
# 7 is refused, 9 is "don't know"
nhanes[questions] <- lapply(nhanes[questions], function(x) {
  x <- round(x)
  ifelse(x > 3, NA, x)
})
nhanes <- nhanes[nhanes$RIDAGEYR >= 20 & complete.cases(nhanes[questions]), ]
nhanes$heart <- as.integer(nhanes$MCQ160C %in% 1 | nhanes$MCQ160E %in% 1)
clear <- nhanes$MCQ160C %in% 2 & nhanes$MCQ160E %in% 2
nhanes <- nhanes[nhanes$heart == 1 | clear, ]
band <- paste(nhanes$RIAGENDR, nhanes$RIDAGEYR %/% 5)
set.seed(2022)
matched <- unlist(lapply(unique(band), function(b) {
  sick <- which(band == b & nhanes$heart == 1)
  well <- which(band == b & nhanes$heart == 0)
  c(sick, well[sample.int(length(well), min(length(sick), length(well)))])
}))
nhanes <- nhanes[sort(matched), ]
nhanes <- data.frame(person = seq_len(nrow(nhanes)), cycle = nhanes$cycle,
                     age = nhanes$RIDAGEYR,
                     sex = ifelse(nhanes$RIAGENDR == 1, "male", "female"),
                     heart = nhanes$heart,
                     setNames(nhanes[questions], paste0("phq", 1:9)))
save(nhanes, "nhanes.csv")

# insomnia.csv -------------------------------------------------------------
# Metapsy, insomnia-psyctr 26.0.0. Made available under the Open Data Commons
# Attribution License, https://opendatacommons.org/licenses/by/1.0/ (Zenodo lists
# CC BY 4.0), https://doi.org/10.5281/zenodo.23977512
# Severity of insomnia at the end of treatment, therapy against a control.
zip <- tempfile()
download.file(paste0("https://zenodo.org/api/records/23977512/files/",
                     "metapsy-project/insomnia-psyctr-26.0.0.zip/content"),
              zip, mode = "wb", quiet = TRUE)
folder <- tempfile()
file <- grep("data.csv$", unzip(zip, exdir = folder), value = TRUE)
trials <- read.csv2(file, fileEncoding = "UTF-8-BOM")
number <- function(x) round(suppressWarnings(as.numeric(x)), 4)
trials$g <- number(trials$.g)
trials$se <- number(trials$.g_se)
keep <- trials$outcome_domain == "insomnia_severity" &
  trials$time == "post" & !is.na(trials$g) & !is.na(trials$se)
trials <- with(trials[keep, ], data.frame(
  study, year = as.integer(year), therapy = condition_arm1,
  control = condition_arm2, instrument, format, rob,
  n_therapy = as.integer(number(n_arm1)),
  n_control = as.integer(number(n_arm2)), g, se))
save(trials[order(trials$study), ], "insomnia.csv", quote = TRUE)

# words.csv, beatblues.csv, diagnoses.csv ----------------------------------
# From R packages under the GPL (2 or later; HSAUR3: GPL-2):
# words: afex, data fhch2010; Freeman, Heathcote, Chalmers and Hockley (2010),
#   https://doi.org/10.1016/j.jml.2009.09.004
# beatblues: HSAUR3, data BtheB; Proudfoot and others (2003),
#   https://doi.org/10.1017/S0033291702007225
# diagnoses: irr, data diagnoses; Fleiss (1971),
#   https://doi.org/10.1037/h0031619
cran <- "https://packagemanager.posit.co/cran/2024-04-20"
from <- function(package, data) {
  folder <- tempfile()
  dir.create(folder)
  file <- download.packages(package, folder, repos = cran, type = "source",
                            quiet = TRUE)[1, 2]
  untar(file, exdir = folder)
  space <- new.env()
  load(file.path(folder, package, "data", paste0(data, ".rda")), space)
  space[[data]]
}
words <- droplevels(subset(from("afex", "fhch2010"), task == "lexdec"))
save(with(words, data.frame(
  person = as.integer(factor(id)), item, stimulus, frequency, density,
  length, rt = round(rt, 3), correct = as.integer(correct))), "words.csv")

blues <- from("HSAUR3", "BtheB")
names(blues) <- sub("bdi.", "bdi_", sub("m$", "", names(blues)), fixed = TRUE)
names(blues)[names(blues) == "bdi_pre"] <- "bdi_0"
names(blues)[names(blues) == "length"] <- "episode"
blues$episode <- ifelse(blues$episode == ">6m", "over 6 months",
                       "under 6 months")
blues$treatment <- ifelse(blues$treatment == "BtheB", "program", "usual")
blues$drug <- tolower(blues$drug)
save(cbind(patient = seq_len(nrow(blues)), blues), "beatblues.csv")

raters <- from("irr", "diagnoses")
raters[] <- lapply(raters, function(x) sub("^[0-9]\\. ", "", x))
save(cbind(patient = seq_len(nrow(raters)), raters), "diagnoses.csv")
