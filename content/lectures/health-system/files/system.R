# Makes the SIMULATED files of the course on health systems:
#
#   staff.csv, tasks.csv, mornings.csv
#
# The province, its places of care and its patients do not exist. Each TRUTH
# below was chosen by us. The files show how something can be worked out; they
# are no evidence about any country. actors.csv, documents.csv and options.csv
# were invented and typed by hand.
#
# Run it in this directory: Rscript system.R
RNGversion("4.3.0")
save <- function(data, file)
  write.csv(data, file, row.names = FALSE, quote = FALSE, na = "")

# tasks.csv: what a nurse does in a health centre, minutes a patient --------
tasks <- data.frame(
  task = c("Greeting and measuring", "Seeing a patient alone",
           "Helping the doctor", "Giving medicine and advice",
           "Writing it down"),
  share = c(1, 0.6, 0.4, 0.8, 1),     # of patients who need it
  minutes = c(4, 11, 7, 4, 5))
save(tasks, "tasks.csv")

# staff.csv: nurses at the 72 health centres, end of 2023 ------------------
# TRUTH: the ministry gives posts by a fixed rule and not by work, and posts
# far from the capital stay empty and lose people faster.
set.seed(2501)
places <- read.csv("../../digital-health/files/facilities.csv")
centres <- places[places$kind == "health centre", ]
n <- nrow(centres)
posts <- ifelse(centres$staff >= 28, 10, ifelse(centres$staff >= 20, 8, 6))
filled <- rbinom(n, posts, plogis(3 - 0.027 * centres$km))
filled <- pmax(filled, 1) + (centres$km < 40) * rpois(n, 2.6) # lent or extra
left <- rbinom(n, filled, plogis(-3 + 0.011 * centres$km))
hired <- pmin(rbinom(n, posts, plogis(-2 - 0.012 * centres$km)), filled)
save(data.frame(facility = centres$facility, district = centres$district,
                km = centres$km, visits = centres$visits, posts, filled,
                left, hired), "staff.csv")

# mornings.csv: 20 mornings at one health centre ---------------------------
# TRUTH: the door opens at 8. Two nurses, first come first served. Half of the
# people are there before the door opens; the rest come through the morning.
set.seed(2502)
kinds <- c("new complaint", "blood pressure", "child")
mean_minutes <- c(9, 5.5, 7.5)
one <- function(day) {
  people <- rpois(1, 56)
  early <- rbinom(1, people, 0.5)
  arrived <- sort(round(c(rnorm(early, -12, 14),
                          runif(people - early, 0, 210)), 1))
  kind <- sample(3, people, TRUE, c(0.45, 0.3, 0.25))
  minutes <- round(rgamma(people, 3, 3 / mean_minutes[kind]) + 0.5, 1)
  free <- c(0, 0)
  began <- numeric(people)
  for (i in seq_len(people)) {
    k <- which.min(free)
    began[i] <- max(free[k], arrived[i], 0)
    free[k] <- began[i] + minutes[i]
  }
  data.frame(morning = day, patient = seq_len(people), kind = kinds[kind],
             arrived, began = round(began, 1), minutes)
}
save(do.call(rbind, lapply(1:20, one)), "mornings.csv")
