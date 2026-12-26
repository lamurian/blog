# Makes therapy.csv. The trial is SIMULATED: nobody was ever randomised, and no
# patient of the clinic ever answered a questionnaire. Only patient, age, sex and
# disease come from heart.csv. The course on statistics in psychology needs
# patients within therapists, weekly scores and a step in between, and the open
# data have none of them together.
#
# Run it in this directory: Rscript therapy.R
RNGversion("4.3.0")
heart <- unique(read.csv("heart.csv"))
set.seed(2027)

n <- nrow(heart)
disease <- as.integer(heart$target == 0) # the label is reversed
patient <- as.integer(rownames(heart))

# 16 therapists. Each sees patients of both arms, so that the arms can be
# compared within a therapist. 1 is counselling, 0 is friendly phone calls.
therapist <- sample(rep(1:16, length.out = n))
arm <- ave(runif(n), therapist, FUN = function(x) rank(x) %% 2)
skill <- rnorm(16, 0, 1)      # points on the PHQ-9, whatever the arm
gift <- rnorm(16, 0, 0.09)    # points a week more or less from counselling

# Before the trial. One hidden number, distress, pushes all three scores.
distress <- rnorm(n)
true_phq <- 11.5 + 3.4 * distress + 0.8 * (heart$sex == 0) + 0.6 * disease
bounded <- function(x, high) pmin(pmax(round(x), 0), high)
phq_screen <- bounded(true_phq + rnorm(n, 0, 1.9), 27) # one week earlier
stress <- bounded(26 + 6 * distress + rnorm(n, 0, 6), 56)   # PSS-14
insomnia <- bounded(12 + 3.2 * distress + rnorm(n, 0, 4), 28) # ISI
travel <- bounded(rgamma(n, 3, 0.08), 120)                  # minutes, one way

# What counselling is meant to change: avoiding activity for fear of the heart,
# 0 to 40. "hope" is seen by nobody. It lowers avoidance AND the PHQ-9, so the
# step from avoidance to depression is confounded, as it would be in life.
hope <- rnorm(n)
avoid_0 <- 22 + 3 * distress + rnorm(n, 0, 5)
drop <- -1 - 5 * arm - 2 * hope + rnorm(n, 0, 3.5) # change by week 6

# The PHQ-9 in week w. TRUTH: of the 2.7 points that counselling takes off by
# week 12, 1.5 go through avoidance (0.3 x 5) and 1.2 do not (0.1 a week).
own <- rnorm(n, 0, 0.12) # every patient's own pace
weeks <- 0:12
phq <- sapply(weeks, function(w) {
  level <- true_phq + skill[therapist] +
    w * (-0.18 + own + arm * (-0.10 + gift[therapist])) +
    0.3 * drop * pmin(w, 6) / 6 - 1.0 * hope * w / 12
  bounded(level + rnorm(n, 0, 1.9), 27)
})
avoid <- sapply(c(0, 6, 12), function(w)
  bounded(avoid_0 + drop * pmin(w, 6) / 6 + rnorm(n, 0, 2), 40))

# Sessions attended, weeks 1 to 12. Far to travel, later in the trial and
# phone calls instead of counselling: fewer. Therapists and patients differ.
keen <- rnorm(n, 0, 0.9)
warm <- rnorm(16, 0, 0.5)
came <- sapply(1:12, function(w) rbinom(n, 1, plogis(
  2.1 + 0.4 * arm - 0.025 * (travel - 37) - 0.07 * (w - 1) +
    0.02 * (heart$age - 54) + keen + warm[therapist])))

# Leaving the trial depends on the last score that we saw and on travel, so the
# answers are missing at random given what is recorded. Nothing after that.
gone <- rep(13, n)
for (w in 2:12) {
  risk <- plogis(-5.0 + 0.13 * phq[, w] + 0.012 * (travel - 37))
  gone <- ifelse(gone == 13 & runif(n) < risk, w, gone)
}
long <- do.call(rbind, lapply(weeks, function(w) {
  here <- w < gone
  data.frame(patient, age = heart$age, sex = heart$sex, disease,
             therapist, arm = ifelse(arm == 1, "counselling", "calls"),
             travel, phq_screen, stress, insomnia, week = w,
             attended = if (w == 0) NA else ifelse(here, came[, w], NA),
             phq = ifelse(here, phq[, w + 1], NA),
             avoid = if (w %in% c(0, 6, 12))
               ifelse(here, avoid[, w / 6 + 1], NA) else NA)
}))
long <- long[order(long$patient, long$week), ]
write.csv(long, "therapy.csv", row.names = FALSE, quote = FALSE, na = "")
