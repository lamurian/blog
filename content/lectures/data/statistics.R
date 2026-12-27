# Makes the data files of the statistics course from their public sources,
# keeping only the rows and columns that the lectures use:
#
#   hospitals.csv, nhefs.csv, isis2.csv
#
# Run it in this directory: Rscript statistics.R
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

# hospitals.csv ------------------------------------------------------------
# The three other hospitals of the Heart Disease data, whose first hospital is
# cleveland.csv: same columns, same codes. UCI Machine Learning Repository,
# CC BY 4.0, https://doi.org/10.24432/C52P4X. Investigators: Andras Janosi
# (Budapest), William Steinbrunn (Zurich), Matthias Pfisterer (Basel) and
# Robert Detrano (Long Beach and Cleveland).
# A blank or -9 is missing. Zeros are left as they are: a cholesterol or a
# blood pressure of 0 is no measurement, and the lectures find that out.
uci <- paste0("https://archive.ics.uci.edu/ml/",
              "machine-learning-databases/heart-disease/processed.")
measured <- c("age", "sex", "cp", "trestbps", "chol", "fbs", "restecg",
              "thalach", "exang", "oldpeak", "slope", "ca", "thal", "num")
sites <- c(budapest = "hungarian", switzerland = "switzerland",
           longbeach = "va")
hospitals <- do.call(rbind, lapply(names(sites), function(site) cbind(
  hospital = site,
  read.csv(fetch(paste0(uci, sites[[site]], ".data")), header = FALSE,
           col.names = measured, na.strings = c("?", "-9", "-9.0")))))
save(hospitals, "hospitals.csv")

# nhefs.csv ----------------------------------------------------------------
# NHANES I Epidemiologic Followup Study, National Center for Health Statistics
# (CDC), public use files. For statistics only; nobody may try to find out who
# a person is, so the number of the person is left out. The selection of 1,629
# smokers is that of Hernan and Robins, Causal Inference: What If.
raw <- read.csv(fetch("https://miguelhernan.org/s/nhefs.csv"))
raw <- raw[!is.na(raw$qsmk), ]
nhefs <- data.frame(
  quit = raw$qsmk,                         # between 1971 and 1982
  sex = ifelse(raw$sex == 1, "female", "male"),
  race = ifelse(raw$race == 1, "black or other", "white"),
  age = raw$age, education = raw$education,
  cigarettes = raw$smokeintensity, years = raw$smokeyrs,
  exercise = c("much", "moderate", "little")[raw$exercise + 1],
  active = c("very", "moderately", "inactive")[raw$active + 1],
  height = round(raw$ht, 1), weight_71 = raw$wt71,
  weight_82 = round(raw$wt82, 2), gain = round(raw$wt82_71, 2))
save(nhefs, "nhefs.csv")

# isis2.csv ----------------------------------------------------------------
# Deaths from vascular causes within five weeks among 17,187 patients with a
# suspected heart attack. ISIS-2 (1988), Lancet, 332(8607), 349-360,
# https://doi.org/10.1016/S0140-6736(88)92833-4. The abstract gives the cells
# with both drugs and with neither, and the totals for each drug; the other
# two cells follow by subtraction.
both <- c(343, 4292)
neither <- c(568, 4300)
streptokinase <- c(791, 8592)
aspirin <- c(804, 8587)
cells <- rbind(neither, streptokinase - both, aspirin - both, both)
stopifnot(neither + (aspirin - both) == c(1029, 8595),
          neither + (streptokinase - both) == c(1016, 8600))
save(data.frame(streptokinase = c(0, 1, 0, 1), aspirin = c(0, 0, 1, 1),
                patients = cells[, 2], deaths = cells[, 1]), "isis2.csv")
