# Makes trial.csv. The trial is SIMULATED: nobody was ever randomised. Only
# age, sex and disease come from heart.csv. The health economics course needs
# costs, quality of life and time to an event in two groups, and the real data
# have none of them.
#
# Run it in this directory: Rscript trial.R
heart <- unique(read.csv("heart.csv"))
values <- read.csv("eq5d.csv")
# 400 seeds were tried. This one gives a sample close to the truth it is drawn
# from (0.051 QALYs and US$ 245 a patient in the first year, on average), so
# that the lectures are about method and not about an odd draw.
set.seed(2099)

n <- nrow(heart)
disease <- as.integer(heart$target == 0) # the label is reversed
arm <- sample(rep(0:1, length.out = n))  # 1 is the exercise programme
patient <- as.integer(rownames(heart))

# EQ-5D-5L: five answers from 1 (no problems) to 5. One hidden number, how ill
# a patient feels, pushes all five; the programme lowers it at 6 and 12 months.
loss <- function(answers) {
  dims <- unique(values$dimension)
  rowSums(sapply(1:5, function(d)
    values$loss[values$dimension == dims[d]][answers[, d]]))
}
answer <- function(ill) sapply(c(0.1, -0.7, 0, 0.55, 0.2), function(shift)
  pmin(pmax(round(1.35 + 0.75 * (ill + shift) + rnorm(n, 0, 0.45)), 1), 5))
ill <- rnorm(n, -0.15 + 0.3 * disease + 0.012 * (heart$age - 54), 0.7)
eq <- list(answer(ill),
           answer(ill - 0.05 - 0.33 * arm + rnorm(n, 0, 0.3)),
           answer(ill - 0.05 - 0.45 * arm + rnorm(n, 0, 0.3)))
profile <- sapply(eq, function(x) apply(x, 1, paste, collapse = ""))

# What each patient used in the first year. Most spend no night in hospital;
# a few spend many.
sessions <- ifelse(arm == 1, rbinom(n, 104, rbeta(n, 6, 3)), 0)
visits <- rnbinom(n, 1.2, mu = exp(1 + 0.35 * ill - 0.25 * arm))
admitted <- rbinom(n, 1, plogis(-1.6 + 0.6 * ill - 0.35 * arm))
nights <- admitted * (1 + rnbinom(n, 0.8, mu = 8))
days_lost <- ifelse(heart$age < 60,
                    rnbinom(n, 0.7, mu = exp(1.9 + 0.4 * ill - 0.2 * arm)), 0)

# Three years of follow-up, in months: the first heart attack, and death. The
# programme lowers the rate of the first; death is far likelier after one.
rate <- 0.075 * exp(0.035 * (heart$age - 54) + 0.4 * (disease - 0.46)) *
  ifelse(arm == 1, 0.70, 1)
attack <- 12 * rexp(n, rate)
before <- 12 * rexp(n, 0.016 * exp(0.08 * (heart$age - 54)))
after <- attack + 12 * rexp(n, 0.14 * exp(0.05 * (heart$age - 54)))
at_once <- runif(n) < 0.10
death <- ifelse(before < attack, before, ifelse(at_once, attack, after))
end <- 12 * runif(n, 2.4, 3) # the last patients joined late
event_month <- round(pmin(attack, death, end), 1)
event <- as.integer(pmin(attack, death) <= end)
death_month <- round(pmin(death, end), 1)
died <- as.integer(death <= end)

# Some answers are missing, more often without the programme and in those who
# felt worse at the start. The dead have none.
start <- 1 - loss(eq[[1]])
quit <- runif(n) < plogis(-1.1 - 0.6 * arm - 1.8 * (start - 0.75))
skipped <- runif(n) < 0.05
profile[quit | death < 12, 3] <- NA
profile[(quit & runif(n) < 0.4) | skipped | death < 6, 2] <- NA
for (use in c("visits", "nights", "days_lost"))
  assign(use, replace(get(use), quit & death >= 12, NA))

write.csv(
  data.frame(patient, age = heart$age, sex = heart$sex, disease,
             arm = c("usual", "programme")[arm + 1],
             eq_0 = profile[, 1], eq_6 = profile[, 2], eq_12 = profile[, 3],
             sessions, visits, nights, days_lost,
             event_month, event, death_month, died),
  "trial.csv", row.names = FALSE, quote = FALSE, na = "")
