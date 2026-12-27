# Makes clinic.csv. These patients and visits are SIMULATED: nobody in this
# file exists, and it says nothing about whether any medicine works. The course
# on causal inference needs a treatment that starts when a measurement is bad
# and then changes that measurement, with a truth that can be checked.
#
# Run it in this directory: Rscript clinic.R
#
# 2,500 patients with high blood pressure and no treatment, seen every three
# months for three years (visits 0 to 11). At each visit the doctor measures
# the pressure and may start a medicine, which nobody then stops. Before the
# next visit a patient may have a heart attack or stroke, or stop coming.
#
#   pressure  ->  medicine started (the doctor reacts)
#   medicine  ->  lower pressure from the next visit on
#   pressure, medicine  ->  heart attack or stroke
#
# Everything that drives both the medicine and the events is in the file.

# One course of visits. `plan` gives the rule for the medicine: NULL lets the
# doctor decide, otherwise a function of the visit returning 0 or 1.
follow <- function(n, plan = NULL, leaving = TRUE) {
  age <- round(runif(n, 45, 75))
  female <- rbinom(n, 1, 0.5)
  smoker <- rbinom(n, 1, 0.3)
  diabetes <- rbinom(n, 1, plogis(-1.8 + 0.03 * (age - 60)))
  usual <- rnorm(n, 150 + 0.25 * (age - 60) + 4 * diabetes, 11)
  medicine <- rep(0, n)
  here <- rep(TRUE, n)   # still followed, no event yet
  visits <- vector("list", 12)
  for (visit in 0:11) {
    # A year of ageing adds about 1 mm Hg; the medicine takes off 14.
    pressure <- round(usual + 0.25 * visit - 14 * medicine + rnorm(n, 0, 6))
    medicine <- if (!is.null(plan)) rep(plan(visit), n) else
      pmax(medicine, rbinom(n, 1, plogis(
        -2.6 + 0.09 * (pressure - 150) + 0.5 * diabetes)))
    # The risk before the next visit: through the pressure at this visit,
    # and a part of the medicine that does not go through the pressure.
    event <- rbinom(n, 1, plogis(
      -4.75 + 0.04 * (pressure - 150) + 0.05 * (age - 60) + 0.6 * smoker +
        0.6 * diabetes - 0.25 * medicine))
    left <- if (leaving) rbinom(n, 1, plogis(
      -4.4 + 0.02 * (pressure - 150) + 0.4 * smoker)) * (1 - event) else 0
    visits[[visit + 1]] <- data.frame(
      patient = seq_len(n), visit, age, female, smoker, diabetes,
      pressure, medicine, event, left)[here, ]
    here <- here & event == 0 & left == 0
  }
  rows <- do.call(rbind, visits)
  rows[order(rows$patient, rows$visit), ]
}

# The truth, from half a million invented patients under each rule, nobody
# lost: the share with a heart attack or stroke within three years.
truth <- function(n = 5e5) {
  set.seed(2022)
  risk <- function(plan) {
    rows <- follow(n, plan, leaving = FALSE)
    sum(rows$event) / n
  }
  c(always = risk(function(visit) 1), never = risk(function(visit) 0))
}

if (sys.nframe() == 0) {
  set.seed(2022)
  write.csv(follow(2500), "clinic.csv", row.names = FALSE, quote = FALSE)
  print(round(truth(), 4))
}
