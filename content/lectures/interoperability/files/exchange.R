# Makes the SIMULATED files of the course on interoperability:
#
#   registers.csv, catalogue.csv, results.csv, access.csv
#
# Nobody in them exists. The names are common Indonesian names put together by
# lot, the identity numbers start with 99, which no real one does, and the
# people are drawn from the invented district of district.R. Real registers with
# names cannot be shared, and here the truth has to be known.
#
# Run it in this directory: Rscript exchange.R
RNGversion("4.3.0")
save <- function(data, file)
  write.csv(data, file, row.names = FALSE, quote = FALSE, na = "")
one_of <- function(x, n, ...) x[sample.int(length(x), n, TRUE, ...)]
hit <- function(n, p) runif(n) < p

# registers.csv: 600 adults in three registers ------------------------------
set.seed(2301)
district <- read.csv("../../data/district.csv")
people <- district[sort(sample(nrow(district), 600)), ]
n <- nrow(people)
female <- people$sex == "female"
first <- ifelse(female,
  one_of(c("Siti", "Sri", "Dewi", "Nur", "Ani", "Rina", "Wati", "Yuni",
           "Endang", "Fitri", "Ratna", "Lestari", "Maria", "Kartini"), n,
         prob = c(16, 12, 9, 9, 6, 6, 6, 6, 5, 6, 5, 5, 5, 4)),
  one_of(c("Muhammad", "Ahmad", "Agus", "Budi", "Slamet", "Yusuf", "Joko",
           "Bambang", "Hendra", "Rudi", "Eko", "Sutrisno", "Yohanes",
           "Dedi"), n,
         prob = c(18, 12, 9, 9, 7, 6, 6, 6, 5, 5, 6, 4, 4, 3)))
second <- ifelse(female,
  one_of(c("Aminah", "Rahayu", "Lestari", "Hasanah", "Wahyuni", "Handayani",
           "Kurniasih", "Utami", "Sari", "Astuti", "Fatimah", "Susanti"), n),
  one_of(c("Santoso", "Hidayat", "Setiawan", "Wibowo", "Nugroho", "Saputra",
           "Prasetyo", "Rahman", "Gunawan", "Kurniawan", "Susanto",
           "Siregar"), n))
# About one in six has a single name, as is usual in Indonesia.
single <- hit(n, 0.16)
name <- ifelse(single, second, paste(first, second))
born <- as.Date(paste0(2023 - people$age, "-01-01")) +
  floor(runif(n) * 365)
# TRUTH: older people often do not know the day; the clerk writes 1 January.
born[hit(n, ifelse(people$age >= 60, 0.25, 0.02))] <- NA
unknown <- is.na(born)
born[unknown] <- as.Date(paste0(2023 - people$age[unknown], "-01-01"))
number <- paste0("99", sprintf("%014.0f", floor(runif(n) * 1e14)))
# TRUTH: twelve pairs of twins: same day, same village, same family name.
twin <- matrix(sample(which(!single), 24), 2)
for (k in seq_len(ncol(twin))) {
  a <- twin[1, k]
  b <- twin[2, k]
  people$sex[b] <- people$sex[a]
  people$village[b] <- people$village[a]
  born[b] <- born[a]
  alike <- if (people$sex[a] == "female") c("Rina", "Rini") else
    c("Hendra", "Hendri")
  last <- sub(".* ", "", name[a])
  name[c(a, b)] <- paste(alike, last)
}

# TRUTH: how each register spoils what it is told.
swap <- function(x) { # two neighbouring letters or digits change places
  at <- floor(runif(length(x)) * (nchar(x) - 2)) + 2
  paste0(substr(x, 1, at - 1), substr(x, at + 1, at + 1),
         substr(x, at, at), substr(x, at + 2, nchar(x)))
}
respell <- function(x) {
  x <- sub("^Muhammad", one_of(c("Mohamad", "Muh.", "M."), 1), x)
  x <- sub("^Siti", "Sitti", x)
  x <- sub("^Yusuf", "Jusuf", x)
  x <- sub("^Dewi", "Dewy", x)
  x <- sub("Hidayat$", "Hidayah", x)
  sub("Kurniawan$", "Kurniawan S.", x)
}
enter <- function(register, who, blank, typo, moved) {
  m <- length(who)
  poor <- (3 - people$wealth[who]) * 0.06 # the poor lack papers more often
  d <- data.frame(register = register, name = name[who], born = born[who],
                  sex = people$sex[who], village = people$village[who],
                  number = number[who], person = people$person[who])
  other <- hit(m, 2.5 * typo)
  d$name[other] <- vapply(d$name[other], respell, "")
  slip <- hit(m, typo)
  d$name[slip] <- swap(d$name[slip])
  turned <- hit(m, typo) & as.integer(format(d$born, "%d")) <= 12
  d$born[turned] <- as.Date(format(d$born[turned], "%Y-%d-%m"))
  year <- hit(m, typo)
  d$born[year] <- as.Date(paste0(
    as.integer(format(d$born[year], "%Y")) + one_of(c(-1, 1, 10), sum(year)),
    format(d$born[year], "-%m-28")))
  gone <- hit(m, moved)
  d$village[gone] <- one_of(1:96, sum(gone))
  slip <- hit(m, typo / 2)
  d$number[slip] <- swap(d$number[slip])
  d$number[hit(m, blank + poor)] <- NA
  d[sample(m), ]
}
in_clinic <- which(hit(n, 0.55))
in_centre <- which(hit(n, 0.75))
in_lab <- which(hit(n, 0.5))
registers <- rbind(
  enter("clinic", in_clinic, blank = 0.15, typo = 0.03, moved = 0.03),
  enter("centre", in_centre, blank = 0.30, typo = 0.06, moved = 0.02),
  enter("laboratory", in_lab, blank = 0.55, typo = 0.08, moved = 0.05))
# TRUTH: at the health centre six people gave a number that was not their own.
lent <- sample(which(registers$register == "centre" &
                       !is.na(registers$number)), 12)
registers$number[lent[1:6]] <- registers$number[lent[7:12]]
registers$record <- seq_len(nrow(registers))
save(registers[c("record", "register", "name", "born", "sex", "village",
                 "number", "person")], "registers.csv")

# catalogue.csv: what three laboratories call their tests --------------------
line <- function(laboratory, ...) {
  d <- as.data.frame(matrix(c(...), ncol = 6, byrow = TRUE))
  names(d) <- c("code", "name", "unit", "low", "high", "loinc")
  cbind(laboratory, d)
}
# TRUTH: the last column. "GLU" is a fasting test in one place and not in
# another, and LDL is measured in one and calculated in the other two.
catalogue <- rbind(
  line("hospital",
    "1001", "Kolesterol total", "mg/dL", "", "200", "2093-3",
    "1002", "HDL", "mg/dL", "40", "", "2085-9",
    "1003", "LDL direk", "mg/dL", "", "130", "18262-6",
    "1004", "Trigliserida", "mg/dL", "", "150", "2571-8",
    "1010", "Glukosa puasa", "mg/dL", "70", "100", "1558-6",
    "1011", "Glukosa sewaktu", "mg/dL", "70", "140", "2345-7",
    "1012", "HbA1c", "%", "", "5.7", "4548-4",
    "1020", "Kreatinin", "mg/dL", "0.6", "1.2", "2160-0",
    "1030", "Hemoglobin", "g/dL", "12", "17", "718-7"),
  line("private",
    "CHOL", "Cholesterol", "mmol/L", "", "5.2", "14647-2",
    "HDLC", "HDL Chol.", "mmol/L", "1.0", "", "14646-4",
    "LDLC", "LDL Chol.", "mmol/L", "", "3.4", "22748-8",
    "TG", "Triglycerides", "mmol/L", "", "1.7", "14927-8",
    "GLU", "Glucose", "mmol/L", "3.9", "5.6", "14771-0",
    "A1C", "Glycated Hb", "mmol/mol", "", "39", "59261-8",
    "CREA", "Creatinine", "umol/L", "53", "106", "14682-9",
    "HGB", "Haemoglobin", "g/dL", "12", "17", "718-7"),
  line("centre",
    "KOL", "Kol", "mg/dL", "", "200", "2093-3",
    "LDL", "LDL hitung", "mg/dL", "", "130", "13457-7",
    "GLU", "Gula darah", "mg/dL", "70", "140", "2345-7",
    "HB", "Hb", "g/dL", "12", "17", "718-7"))
save(catalogue, "catalogue.csv")

# results.csv: blood of the people in the laboratory's register --------------
set.seed(2302)
who <- registers$record[registers$register == "laboratory"]
# TRUTH: 60 samples were split and went to all three laboratories; the others
# went to one. True values are kept in mg/dL, g/dL and %.
samples <- data.frame(sample = seq_along(who), record = who)
samples$split <- samples$sample %in% sample(samples$sample, 60)
samples$date <- as.Date("2023-01-02") + sort(sample(0:300, length(who), TRUE))
m <- nrow(samples)
truth <- data.frame(hdl = pmax(rnorm(m, 50, 11), 24),
                    ldl = pmax(rnorm(m, 122, 32), 45),
                    tg = exp(rnorm(m, 4.75, 0.42)))
truth$chol <- truth$hdl + truth$ldl + pmin(truth$tg / 5, 60)
truth$fasting <- exp(rnorm(m, 4.56, 0.17))
truth$random <- truth$fasting * runif(m, 1.02, 1.45)
truth$a1c <- (truth$fasting + 46.7) / 28.7 + 0.4
truth$crea <- exp(rnorm(m, -0.12, 0.22))
truth$hb <- rnorm(m, 13.8, 1.4)
# what a laboratory measures, and how it writes the unit
kind <- c("2093-3" = "chol", "14647-2" = "chol", "2085-9" = "hdl",
          "14646-4" = "hdl", "18262-6" = "ldl", "22748-8" = "ldl",
          "13457-7" = "ldl", "2571-8" = "tg", "14927-8" = "tg",
          "1558-6" = "fasting", "14771-0" = "fasting", "2345-7" = "random",
          "4548-4" = "a1c", "59261-8" = "a1c", "2160-0" = "crea",
          "14682-9" = "crea", "718-7" = "hb")
convert <- function(x, kind, unit) switch(unit,
  "mmol/L" = x / c(chol = 38.67, hdl = 38.67, ldl = 38.67, tg = 88.57,
                   fasting = 18.02)[[kind]],
  "umol/L" = x * 88.4,
  "mmol/mol" = 10.93 * x - 23.5,
  x)
digits <- c("mg/dL" = 0, "mmol/L" = 1, "umol/L" = 0, "mmol/mol" = 0,
            "%" = 1, "g/dL" = 1)
rows <- lapply(seq_len(m), function(i) {
  labs <- if (samples$split[i]) c("hospital", "private", "centre") else
    one_of(c("hospital", "private", "centre"), 1, prob = c(4, 3, 3))
  d <- catalogue[catalogue$laboratory %in% labs, ]
  # every laboratory does the cholesterol, and the rest most of the time
  d <- d[kind[d$loinc] == "chol" | hit(nrow(d), 0.7), ]
  d$value <- mapply(function(loinc, unit) {
    k <- kind[[loinc]]
    x <- convert(truth[[k]][i] * exp(rnorm(1, 0, 0.02)), k, unit)
    round(x, if (k == "crea" && unit == "mg/dL") 2 else digits[[unit]])
  }, d$loinc, d$unit)
  data.frame(sample = samples$sample[i], record = samples$record[i],
             date = samples$date[i], d[c("laboratory", "code", "value",
                                         "unit")])
})
results <- do.call(rbind, rows)
# TRUTH: the health centre leaves the unit out now and then, and in March the
# private laboratory sent cholesterol in mg/dL and still wrote mmol/L.
results$unit[results$laboratory == "centre" & hit(nrow(results), 0.12)] <- NA
march <- results$laboratory == "private" & results$code == "CHOL" &
  format(results$date, "%m") == "03"
results$value[march] <- round(results$value[march] * 38.67)
results$result <- seq_len(nrow(results))
save(results[c("result", "sample", "record", "date", "laboratory", "code",
               "value", "unit")], "results.csv")

# access.csv: who opened which record in ninety days ------------------------
set.seed(2303)
staff <- data.frame(user = sprintf("u%02d", 1:60),
  role = rep(c("doctor", "nurse", "pharmacist", "clerk", "laboratory",
               "administrator"), c(12, 24, 5, 9, 7, 3)))
records <- registers$record[registers$register == "clinic"]
start <- as.POSIXct("2023-07-03 00:00:00", tz = "UTC")
clock <- function(k) start + 86400 * sample(0:89, k, TRUE) +
  3600 * pmin(pmax(rnorm(k, 11.5, 2.6), 6), 21)
open <- function(user, record, treating, reason, time = clock(length(user)))
  data.frame(time, user, record, treating, reason)
# TRUTH, ordinary care: each patient has a small team that comes back.
care <- do.call(rbind, lapply(records, function(r) {
  team <- sample(staff$user[staff$role != "administrator"], 5,
                 prob = c(rep(3, 12), rep(3, 24), rep(2, 21)))
  open(one_of(team, 2 + rpois(1, 9)), r, 1, "care")
}))
# TRUTH, a well-known patient: 41 people looked, 8 of them had a reason to.
famous <- records[77]
care <- care[care$record != famous, ]
readers <- sample(staff$user, 41)
care <- rbind(care,
  open(one_of(readers[1:8], 30, prob = 8:1), famous, 1, "care"),
  open(readers[1:8], famous, 1, "care"),
  open(readers[9:41], famous, 0, NA,
       start + 86400 * (40 + rexp(33, 0.6)) + 3600 * runif(33, 7, 21)))
# TRUTH, one curious nurse looks up 25 people who are not in his or her care.
curious <- "u20"
own <- unique(care$record[care$user == curious])
care <- rbind(care, open(rep(curious, 25),
  sample(setdiff(records, c(own, famous)), 25), 0, NA,
  start + 86400 * sample(0:89, 25, TRUE) + 3600 * runif(25, 18, 22)))
# TRUTH, emergencies at night, with a reason typed in; one says only "x".
night <- 18
care <- rbind(care, open(one_of(staff$user[1:36], night),
  sample(setdiff(records, famous), night), 0,
  c("x", one_of(c("emergency: chest pain", "emergency: unconscious",
                  "emergency: fall"), night - 1)),
  start + 86400 * sample(0:89, night, TRUE) +
    3600 * ((runif(night, 21, 30)) %% 24)))
# TRUTH, a shared account at the front desk that never sleeps.
care <- rbind(care, open(rep("u45", 160),
  one_of(setdiff(records, famous), 160), 0, NA,
  start + 86400 * runif(160, 0, 90)))
access <- merge(care, staff)
access <- access[order(access$time), ]
access$entry <- seq_len(nrow(access))
access$time <- format(access$time, "%Y-%m-%d %H:%M")
save(access[c("entry", "time", "user", "role", "record", "treating",
              "reason")], "access.csv")
