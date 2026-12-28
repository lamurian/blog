# The shared microsimulation of the course on health systems. The lecture
# "Twenty Thousand Lives, One at a Time" builds it step by step; other
# lectures load it:
#
#   source("../files/policy.R", chdir = TRUE)
#
# It follows the 20,399 SIMULATED adults of the invented district for 20 years,
# one person and one year at a time. Nobody in it exists. Each year a person
# ages, and chance decides who dies. A policy lowers the blood pressure of some
# people, and that lowers their risk. Nobody is born or moves here.
#
# What is real: death rates by age in Indonesia, 2019 (lifetable.csv), and the
# effects marked "trial" in options.csv. What we made up: the people, the
# prices, the budget and everything marked "assumed" below.
people <- read.csv("../../data/district.csv")
people$high <- with(people,
  sbp >= 140 | dbp >= 90 | told == 1 | treated == 1)
table_of_life <- subset(read.csv("../../data/lifetable.csv"),
                        sex == "both")
options_file <- read.csv("options.csv")

settings <- list(
  budget = 60000,       # US$ a year, invented
  years = 20,
  risk = -log(0.87) / 10, # log risk of death per mm Hg: 13% fewer
                        # deaths for 10 mm Hg less (Ettehad and others 2016)
  # free tablets
  tablet = 9,           # mm Hg, assumed
  start = 0.5,          # told but untreated who start when free, assumed
  c_tablet = 24,        # US$ a year, invented
  # visits
  visit = 5.2,          # mm Hg, trial (Jafar and others 2020)
  reach = 0.8,          # of those with high pressure in a village, assumed
  c_visit = 14,         # US$ a year, invented
  first = "poorest",    # villages visited first: "poorest" or "nearest"
  # salt
  per_gram = 5.8 / 6,   # mm Hg for a gram less a day (He and others 2013)
  grams = 1,            # how much less salt people eat, assumed
  c_salt = 1            # US$ an adult a year, invented
)

# Who is helped, by how many mm Hg, and what it costs in the first year.
reach_of <- function(option, s = settings, d = people) {
  n <- nrow(d)
  # One fixed lot a person, the same for every option.
  set.seed(1301)
  lot <- runif(n)
  drop <- numeric(n)
  cost <- 0
  if (option == "tablets") {
    new <- d$told == 1 & d$treated == 0 & lot < s$start
    drop[new] <- s$tablet
    # Free for everybody on tablets, so we also pay for those who paid before.
    cost <- s$c_tablet * sum(new | d$treated == 1)
  }
  if (option == "visits") {
    villages <- read_villages(d)
    line <- if (s$first == "poorest") order(villages$wealth) else
      order(villages$distance)
    can <- d$high & lot < s$reach
    bill <- cumsum(tabulate(d$village[can], 96)[line]) * s$c_visit
    served <- line[bill <= s$budget]
    seen <- can & d$village %in% served
    drop[seen] <- s$visit
    cost <- s$c_visit * sum(seen)
  }
  if (option == "salt") {
    drop[] <- s$per_gram * s$grams
    cost <- s$c_salt * n
  }
  list(drop = drop, cost = cost, helped = drop > 0)
}
places <- read.csv("../../data/villages.csv")
read_villages <- function(d)
  data.frame(distance = places$distance,
             wealth = as.vector(tapply(d$wealth, d$village, mean)))

# Follow everybody. Returns the year of death (NA: alive at the end).
# The same seed gives everybody the same luck under every option, so that a
# difference comes from the policy and not from the dice.
follow <- function(drop = 0, s = settings, d = people, seed = 1) {
  n <- nrow(d)
  # The risk is relative to people of the same age today, so that without a
  # policy the district dies at the rates of the life table.
  band <- findInterval(d$age, seq(20, 80, 10))
  relative <- exp(s$risk * (d$sbp - ave(d$sbp, band)))
  relative <- relative / ave(relative, band)
  relative <- relative * exp(-s$risk * drop)
  set.seed(seed)
  luck <- matrix(runif(n * s$years), n)
  died <- rep(NA_integer_, n)
  for (t in seq_len(s$years)) {
    m <- table_of_life$m[findInterval(d$age + t - 1, table_of_life$age)]
    dies <- is.na(died) & luck[, t] < 1 - exp(-m * relative)
    died[dies] <- t
  }
  died
}

# Years lived within the 20: half a year in the year of death.
years_lived <- function(died, s = settings)
  ifelse(is.na(died), s$years, died - 0.5)

# One option against carrying on as now.
try_option <- function(option, s = settings, seed = 1, d = people) {
  r <- reach_of(option, s, d)
  now <- follow(0, s, d, seed)
  new <- follow(r$drop, s, d, seed)
  gain <- years_lived(new, s) - years_lived(now, s)
  data.frame(option, helped = sum(r$helped), cost = r$cost,
             deaths = sum(!is.na(now)) - sum(!is.na(new)),
             years = sum(gain),
             poorest = sum(gain[d$wealth == 1]) / sum(gain))
}
