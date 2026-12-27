# Makes the SIMULATED files of the community epidemiology course:
#
#   villages.csv, district.csv, children.csv, forms.csv, reports.csv,
#   cases.csv, smokefree.csv
#
# The district does not exist and nobody in it is real. The course needs a
# place where the truth is known, so that a survey can be compared with it, and
# no open data hold villages, a survey, late reports and a new rule together.
# The levels of hypertension and its care are set near those of the Indonesian
# national survey of 2023 (https://doi.org/10.1136/bmjopen-2025-109588).
#
# Run it in this directory: Rscript district.R
RNGversion("4.3.0")
save <- function(data, file)
  write.csv(data, file, row.names = FALSE, quote = FALSE, na = "")
within <- function(x, low, high) pmin(pmax(x, low), high)

# villages.csv: 96 villages, 12 around each of 8 health centres -------------
set.seed(2045)
v <- 96
villages <- data.frame(village = 1:v, centre = rep(1:8, each = 12))
# centres 1 to 3 lie in and around the town
villages$urban <- rbinom(v, 1, ifelse(villages$centre <= 3, 0.8, 0.12))
villages$distance <- round(ifelse(villages$urban == 1, rgamma(v, 3, 1.8),
                                  1 + rgamma(v, 2.2, 0.32)), 1) # km
homes <- round(ifelse(villages$urban == 1, 95, 60) * rgamma(v, 9, 9)) + 25
# What people in a village share, whatever their own age or wealth.
shared <- rnorm(v, 0, 0.38)
habit <- rnorm(v, 0, 0.75) # how far a village trusts vaccines
rich <- 0.85 * villages$urban - 0.04 * villages$distance + rnorm(v, 0, 0.4)

# district.csv: every adult ------------------------------------------------
house <- data.frame(village = rep(1:v, homes))
house$household <- seq_len(nrow(house))
score <- rich[house$village] + rnorm(nrow(house), 0, 0.8)
house$wealth <- as.integer(cut(rank(score), 5, labels = FALSE)) # 1 poorest
size <- 1 + rbinom(nrow(house), 3, 0.42)
adult <- house[rep(seq_len(nrow(house)), size), ]
n <- nrow(adult)
# ages like those of Indonesian adults in 2023
low <- c(18, 25, 35, 45, 55, 65, 75)
band <- sample(7, n, TRUE, c(0.17, 0.22, 0.21, 0.18, 0.13, 0.065, 0.025))
adult$age <- low[band] + floor(runif(n) * c(7, 10, 10, 10, 10, 10, 13)[band])
adult$sex <- ifelse(runif(n) < 0.505, "female", "male")
man <- adult$sex == "male"
adult$smoker <- rbinom(n, 1, ifelse(man,
  plogis(0.75 - 0.18 * (adult$wealth - 3)), 0.03))
place <- villages[adult$village, ]
# TRUTH, blood pressure. Within a village the poor have more of it; but richer
# and urban villages have more than others (salty bought food, sitting).
adult$sbp <- 128.7 + 0.62 * (adult$age - 42) + 2.5 * man * (adult$age < 50) -
  1.6 * (adult$wealth - 3) + 5 * rich[adult$village] + 11 * shared[adult$village] +
  rgamma(n, 4, 0.20) - 20 + rnorm(n, 0, 9)
adult$dbp <- 77.5 + 0.42 * (adult$sbp - 122) - 0.12 * pmax(adult$age - 55, 0) +
  rnorm(n, 0, 6.5)
sick <- adult$sbp >= 140 | adult$dbp >= 90
# TRUTH, care. Being told depends on age, sex, wealth and distance.
adult$told <- ifelse(sick,
  rbinom(n, 1, plogis(-1.39 + 0.03 * (adult$age - 50) + 0.55 * (!man) +
    0.22 * (adult$wealth - 3) - 0.07 * (place$distance - 4))),
  rbinom(n, 1, 0.012))
adult$treated <- adult$told * rbinom(n, 1, 0.8)
drop <- adult$treated * pmax(rnorm(n, 9, 7), 0)
adult$sbp <- round(within(adult$sbp - drop, 82, 235))
adult$dbp <- round(within(adult$dbp - 0.5 * drop, 45, 135))
adult$person <- seq_len(n)
adult <- adult[c("person", "household", "village", "sex", "age", "wealth",
                 "smoker", "sbp", "dbp", "told", "treated")]
save(adult, "district.csv")
villages$households <- homes
villages$adults <- as.integer(table(adult$village))
villages$people <- round(villages$adults / 0.70) # children included
save(villages, "villages.csv")

# children.csv: every child of 12 to 23 months ------------------------------
# TRUTH: all basic vaccines depend on wealth, distance, the mother's schooling
# and, strongly, on the village (so a cluster survey pays a high price for it).
set.seed(2046)
kids <- house[runif(nrow(house)) < 0.14, ]
m <- nrow(kids)
kids$school <- within(round(6 + 1.5 * (kids$wealth - 2) + rnorm(m, 0, 2.6)),
                      0, 16) # years the mother went to school
far <- villages$distance[kids$village]
kids$vaccinated <- rbinom(m, 1, plogis(0.75 + 0.33 * (kids$wealth - 3) +
  0.07 * (kids$school - 7) - 0.10 * (far - 4) + habit[kids$village]))
kids$child <- seq_len(m)
save(kids[c("child", "household", "village", "wealth", "school",
            "vaccinated")], "children.csv")

# forms.csv: a survey as it comes back from the field -----------------------
# 30 villages drawn with probability proportional to their households, 12
# households each, one adult in each, typed in twice by two people. The faults
# are planted; the list is the answer key of the chapter "fieldwork".
set.seed(2047)
start <- runif(1)
at <- (start + 0:29) / 30 * sum(homes)
chosen <- findInterval(at, c(0, cumsum(homes)), left.open = TRUE)
stopifnot(!anyDuplicated(chosen))
asked <- do.call(rbind, lapply(chosen, function(k) {
  doors <- sample(unique(adult$household[adult$village == k]), 12)
  do.call(rbind, lapply(doors, function(h) {
    at_home <- which(adult$household == h)
    adult[at_home[sample.int(length(at_home), 1)], ]
  }))
}))
f <- nrow(asked)
day <- as.Date("2024-03-04") + rep(0:29, each = 12) +
  2 * (rep(0:29, each = 12) %/% 5)          # Monday to Friday, five villages
worker <- rep(rep(1:6, 5), each = 12)
second <- function(x, s) round(x - rnorm(f, 2, s))
true <- data.frame(
  form = sprintf("F%03d", 1:f), village = asked$village, worker,
  date = format(day), birth_year = 2024 - asked$age, age = asked$age,
  sex = asked$sex, smoker = asked$smoker,
  height = round(ifelse(asked$sex == "male", 163, 152) + rnorm(f, 0, 5.8)),
  weight = NA, sbp1 = asked$sbp, sbp2 = second(asked$sbp, 4),
  dbp1 = asked$dbp, dbp2 = second(asked$dbp, 3),
  told = asked$told, treated = asked$treated)
true$weight <- round((true$height / 100)^2 * within(rnorm(f, 24.2, 3.9), 16, 42), 1)
paper <- true
# FAULT 1: worker 4 rounds every pressure to a multiple of 10.
round10 <- paper$worker == 4
for (p in c("sbp1", "sbp2", "dbp1", "dbp2"))
  paper[round10, p] <- 10 * round(paper[round10, p] / 10)
# FAULT 2: worker 6 took one reading and wrote it twice, on the last three of
# five villages.
lazy <- paper$worker == 6 & rep(1:30, each = 12) > 12
paper$sbp2[lazy] <- paper$sbp1[lazy]
paper$dbp2[lazy] <- paper$dbp1[lazy]
# FAULT 3: seven people who were never told are said to be treated.
wrong <- sample(which(paper$told == 0), 7)
paper$treated[wrong] <- 1
# FAULT 4: nobody at home, or refused: 21 forms have no measurements; 9 more
# answers of "don't know" are written as 9.
away <- sample(f, 21)
paper[away, c("height", "weight", "sbp1", "sbp2", "dbp1", "dbp2")] <- NA
paper$told[sample(setdiff(which(paper$told == 0), wrong), 9)] <- 9
one <- cbind(entry = 1, paper)
two <- cbind(entry = 2, paper)
# FAULT 5: slips of the typists, different in each entry.
swap <- function(x) { # 142 becomes 124
  x <- as.character(x)
  k <- nchar(x)
  as.numeric(paste0(substr(x, 1, k - 2), substr(x, k, k), substr(x, k - 1, k - 1)))
}
full <- setdiff(1:f, away)
slip <- function(data, column, rows, change) {
  data[rows, column] <- change(data[rows, column])
  data
}
different <- function(column, k) { # rows where swapping changes something
  x <- paper[[column]][full]
  sample(full[(x %% 10) != (x %/% 10) %% 10], k)
}
one <- slip(one, "sbp1", different("sbp1", 6), swap)
two <- slip(two, "sbp1", different("sbp1", 4), swap)
two <- slip(two, "age", different("age", 5), swap)
one <- slip(one, "height", sample(full, 4), function(x) x / 100) # in metres
two <- slip(two, "weight", sample(full, 3), function(x) x * 10)  # no point
one <- slip(one, "dbp1", sample(full, 2), function(x) x * 10 + 5)
# FAULT 6: one form typed in under the number of another in entry 1, and three
# forms entered twice in entry 2.
one$form[214] <- one$form[213]
two <- rbind(two, two[c(48, 171, 305), ])
# FAULT 7: the second typist writes dates as day/month/year.
two$date <- format(as.Date(two$date), "%d/%m/%Y")
save(rbind(one, two), "forms.csv")

# cases.csv, reports.csv: watery diarrhoea at the 8 health centres ----------
# 156 weeks from Monday 3 January 2022. TRUTH: more in the rains, and two
# outbreaks: centre 5 in weeks 60 to 64, centre 2 in weeks 121 to 124. Centre 7
# often sends its report late or not at all; when it was not sent the count is
# missing, which is not the same as no cases.
set.seed(2048)
weeks <- 156
served <- tapply(villages$people, villages$centre, sum)
season <- 1 + 0.45 * cos(2 * pi * ((1:weeks) - 4) / 52.18)
expected <- outer(1:weeks, 1:8, function(w, k)
  served[k] * 1.15 / 1000 * season[w])
extra <- matrix(0, weeks, 8)
extra[60:64, 5] <- c(5, 14, 19, 11, 4)
extra[121:124, 2] <- c(4, 9, 11, 5)
count <- matrix(rnbinom(weeks * 8, 6, mu = expected), weeks) +
  matrix(rpois(weeks * 8, extra), weeks)
monday <- as.Date("2022-01-03") + 7 * (0:(weeks - 1))
line <- expand.grid(week = 1:weeks, centre = 1:8)
line <- line[rep(seq_len(nrow(line)), as.vector(count)), ]
k <- nrow(line)
visit <- monday[line$week] + sample(0:5, k, TRUE, c(4, 3, 3, 3, 2, 2))
burst <- extra[cbind(line$week, line$centre)] > 0
line$age <- ifelse(runif(k) < ifelse(burst, 0.25, 0.45), floor(runif(k) * 5),
                   5 + floor(65 * rbeta(k, 1, 1.8)))
line$sex <- ifelse(runif(k) < 0.5, "female", "male")
nearby <- split(villages, villages$centre)
line$village <- mapply(function(c, b) {
  d <- nearby[[c]]
  # in both outbreaks most cases come from three villages with one well
  sample(d$village, 1, prob = d$people * exp(-0.05 * d$distance) *
           ifelse(b & d$village %in% d$village[4:6], 9, 1))
}, line$centre, burst)
line$onset <- visit - rgeom(k, 0.42)
line$visit <- visit
# days from the visit until the district has the case on its list
slow <- c(3, 3, 4, 4, 5, 5, 15, 4)
line$reported <- visit + 1 + rnbinom(k, 1.6, mu = slow[line$centre])
line <- line[order(line$visit, line$centre), ]
line$case <- seq_len(k)
save(line[c("case", "centre", "village", "age", "sex", "onset", "visit",
            "reported")], "cases.csv")
reports <- expand.grid(week = 1:weeks, centre = 1:8)
reports$monday <- monday[reports$week]
sent <- rbinom(nrow(reports), 1, ifelse(reports$centre == 7, 0.68, 0.96))
sent[reports$centre == 5 & reports$week %in% 60:64] <- 1
sent[reports$centre == 2 & reports$week %in% 121:124] <- 1
on_time <- rbinom(nrow(reports), 1, ifelse(reports$centre == 7, 0.45, 0.88))
reports$sent <- sent
reports$on_time <- ifelse(sent == 1, on_time, NA)
reports$cases <- ifelse(sent == 1, as.vector(count), NA)
save(reports, "reports.csv")

# smokefree.csv: heart attacks before and after a rule ----------------------
# Two cities of the province over 72 months, 2018 to 2023, far larger than the
# district above. The capital made public places smoke-free from January 2021 (month 37);
# the neighbour did not. TRUTH: the rule takes 12% off at once and changes no
# slope; both cities share a slow rise and the seasons, and both lose 6% in
# April to December 2020, when people stayed away from hospitals.
set.seed(2049)
month <- 1:72
town <- function(people, level, effect) {
  now <- round(people * (1 + 0.0009 * (month - 1)))
  mu <- now * level / 1e5 * exp(0.0022 * (month - 36) +
    0.07 * cos(2 * pi * (month - 1) / 12) - 0.062 * (month %in% 28:36) +
    log(1 - effect) * (month >= 37))
  data.frame(month, date = format(as.Date("2018-01-01") +
               round(30.4375 * (month - 1)) + 1, "%Y-%m"),
             people = now, attacks = rnbinom(72, 300, mu = mu))
}
smokefree <- rbind(cbind(city = "capital", town(2140000, 14.5, 0.12)),
                   cbind(city = "neighbour", town(1760000, 13.2, 0)))
smokefree$rule <- as.integer(smokefree$city == "capital" &
                               smokefree$month >= 37)
save(smokefree, "smokefree.csv")
