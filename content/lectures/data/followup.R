# Makes followup.csv. The follow-up is SIMULATED: these visits never happened.
# Only patient, age, sex and the starting values come from heart.csv. The course
# needs repeated measurements and counts, and the real data have neither.
#
# Run it in this directory: Rscript followup.R
heart <- read.csv("heart.csv")
set.seed(2020)

n <- 60
patient <- sort(sample(which(heart$chol >= 240), n))
start <- heart[patient, ]

# Weekly exercise sessions each patient was offered, 20 patients each.
sessions <- sample(rep(1:3, each = n / 3))

# Cholesterol falls a little by month 3 and a little more by month 6.
chol_0 <- start$chol
chol_3 <- round(chol_0 - 10 + rnorm(n, 0, 18))
chol_6 <- round(chol_0 - 18 + rnorm(n, 0, 20))

# Breathlessness on stairs, from 0 (none) to 4 (severe).
limit <- function(x) pmin(pmax(round(x), 0), 4)
severity <- rnorm(n, 2.3, 0.9)
breath_0 <- limit(severity)
breath_3 <- limit(severity - 0.3 + rnorm(n, 0, 0.6))
breath_6 <- limit(severity - 0.8 + rnorm(n, 0, 0.6))

# Chest pain during exercise: as recorded at the start, then after six months.
angina_0 <- start$exang
angina_6 <- rbinom(n, 1, ifelse(angina_0 == 1, 0.45, 0.08))

# Unplanned clinic visits in the year; more sessions, fewer visits.
visits <- rpois(n, exp(1.3 - 0.35 * sessions + 0.02 * (start$age - 55)))

write.csv(
  data.frame(patient, age = start$age, sex = start$sex, sessions,
             chol_0, chol_3, chol_6, breath_0, breath_3, breath_6,
             angina_0, angina_6, visits),
  "followup.csv", row.names = FALSE, quote = FALSE
)
