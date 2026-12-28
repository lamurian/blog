# Makes the SIMULATED files of the course on digital health:
#
#   apps.csv, facilities.csv, lists.csv, load.csv, outages.csv, releases.csv,
#   rollout.csv, costs.csv, permits.csv
#
# The province, its facilities, its programs and its data office do not exist.
# Each TRUTH below was chosen by us. The files show how something can be worked
# out; they are no evidence about any country, product or programme.
#
# Run it in this directory: Rscript province.R
RNGversion("4.3.0")
save <- function(data, file)
  write.csv(data, file, row.names = FALSE, quote = FALSE, na = "")
one_of <- function(x, n, ...) x[sample.int(length(x), n, TRUE, ...)]
hit <- function(n, p) runif(n) < p
within <- function(x, low, high) pmin(pmax(x, low), high)

# facilities.csv: 120 places of care in ten districts -----------------------
# District 1 is the district of the epidemiology course; its eight health
# centres are the first eight rows.
set.seed(2401)
n <- 120
kind <- c(rep("health centre", 72), rep("clinic", 38), rep("hospital", 10))
district <- c(rep(1:9, each = 8), one_of(1:10, 38), 1:10)
district[61:72] <- 10                        # district 10 is large and far
district[9:60] <- rep(2:9, length.out = 52)
distance <- c(4, 22, 31, 38, 45, 57, 66, 78, 92, 140)[district]
km <- round(within(distance + rnorm(n, 0, 9), 1, 190))   # to the capital
urban <- as.integer(hit(n, plogis(1.6 - 0.05 * km +
                                    1.2 * (kind != "health centre"))))
# TRUTH: power and network fall with distance; hospitals are better off.
better <- kind == "hospital"
power <- round(within(24.5 - 0.09 * km + 2 * urban + rnorm(n, 0, 3) +
                        3 * better, 3, 24))
backup <- ifelse(better | hit(n, 0.25), "generator",
                 ifelse(hit(n, 0.2), "solar", "none"))
network <- ifelse(hit(n, plogis(-0.4 + 1.8 * urban + 2 * better)), "fixed",
                  ifelse(hit(n, plogis(3.6 - 0.02 * km)), "mobile", "none"))
online <- round(within(ifelse(network == "fixed", 94, ifelse(network ==
  "mobile", 76 - 0.15 * km, 0)) - 1.6 * (24 - power) * (backup == "none") +
  rnorm(n, 0, 6), 0, 99.5) * (network != "none"))
staff <- round(ifelse(better, 180, ifelse(kind == "clinic", 9, 24)) *
                 exp(rnorm(n, 0, 0.3)))
visits <- round(staff * ifelse(better, 1.6, 2.6) * exp(rnorm(n, 0, 0.25)))
computers <- pmax(round(staff * ifelse(better, 0.45, 0.22) *
                          exp(rnorm(n, 0, 0.35)) - 0.012 * km), 1)
working <- rbinom(n, computers, within(0.88 - 0.0016 * km, 0.4, 0.95))
trained <- rbinom(n, staff, within(0.42 - 0.0012 * km + 0.1 * better, 0.05, 1))
technician <- as.integer(better | hit(n, plogis(-2.6 + 1.3 * urban)))
record <- ifelse(better, "program", ifelse(hit(n, plogis(-1.1 + 1.1 * urban)),
                                           "program", "paper"))
programmes <- pmax(1, round(rnorm(n, ifelse(kind == "clinic", 3, 6), 1.3)))
facilities <- data.frame(
  facility = 1:n, kind, district, urban, km, power, backup, network, online,
  staff, trained, technician, computers, working, visits, record,
  reports = programmes)      # separate programs that want the same numbers
save(facilities, "facilities.csv")

# lists.csv: the same places in three lists ---------------------------------
# TRUTH: `facility` is the row in facilities.csv, 901 to 906 are places that
# have closed, and no real list has this column.
set.seed(2402)
words <- c("Melati", "Mawar", "Kenanga", "Anggrek", "Cempaka", "Teratai",
           "Dahlia", "Flamboyan", "Bougenvil", "Kamboja", "Seroja", "Tanjung")
prefix <- c("health centre" = "Puskesmas", clinic = "Klinik", hospital = "RSUD")
all <- expand.grid(w = words, s = c("", " Timur", " Barat", " Baru"),
                   stringsAsFactors = FALSE)
title <- character(n)
for (k in names(prefix)) {
  at <- which(kind == k)
  pool <- paste0(all$w, all$s, rep(c("", " II"), each = nrow(all)))
  title[at] <- paste(prefix[[k]], sample(pool, length(at)))
}
place <- data.frame(facility = c(1:n, 901:906),
  name = c(title, paste("Puskesmas", words[1:6], "Lama")),
  kind = c(kind, rep("health centre", 6)),
  district = c(district, 2:7), beds = NA)
short <- function(x) {
  x <- sub("Puskesmas", one_of(c("PKM", "Puskesmas", "Pusk."), 1), x)
  x <- sub(" II$", one_of(c(" 2", " II"), 1), x)
  if (hit(1, 0.25)) x <- sub("a([a-z])", "\\1a", x)     # two letters swapped
  if (hit(1, 0.2)) x <- toupper(x)
  x
}
list_of <- function(who, keep, code, messy) {
  p <- place[keep, ]
  p$name[messy] <- vapply(p$name[messy], short, "")
  data.frame(list = who, code = code(nrow(p)), p[c("name", "kind",
             "district", "facility")])
}
in_ministry <- c(hit(n, 0.93), rep(TRUE, 6))       # keeps what has closed
in_insurer <- c(hit(n, 0.82), hit(6, 0.3))         # only those with a contract
in_vaccine <- c(kind != "clinic" & hit(n, 0.95), hit(6, 0.5))
lists <- rbind(
  list_of("ministry", in_ministry, function(m) sprintf("M%04d",
    sort(sample(1000:1999, m))), hit(sum(in_ministry), 0.1)),
  list_of("insurer", in_insurer, function(m) sprintf("%06d",
    sample(200000:299999, m)), hit(sum(in_insurer), 0.6)),
  list_of("vaccines", in_vaccine, function(m) sprintf("V-%03d", 1:m),
    hit(sum(in_vaccine), 0.8)))
twice <- lists[sample(which(lists$list == "ministry" &
                              lists$facility < 900), 4), ]
twice$code <- sprintf("M%04d", 2001:2004)          # entered twice by hand
twice$name <- vapply(twice$name, short, "")
lists <- rbind(lists, twice)
moved <- which(lists$list == "vaccines" & lists$facility < 900)
moved <- sample(moved, 5)
lists$district[moved] <- lists$district[moved] %% 10 + 1   # wrong district
lists$checked <- 2023 - ifelse(lists$list == "ministry",
  rpois(nrow(lists), 2.4), rpois(nrow(lists), 0.8))        # year last looked at
lists <- lists[order(match(lists$list, c("ministry", "insurer", "vaccines")),
                     lists$code), ]
save(lists[c("list", "code", "name", "kind", "district", "checked",
             "facility")], "lists.csv")

# load.csv: requests to the shared platform, every hour of 2023 --------------
# TRUTH: grows through the year, peaks on Monday at nine, falls at night and at
# the weekend, and jumps when monthly reports are due (first two working days).
set.seed(2403)
time <- seq(as.POSIXct("2023-01-01 00:00", tz = "UTC"), by = "hour",
            length.out = 8760)
part <- as.POSIXlt(time)
hour <- part$hour
day <- part$wday                                   # 0 is Sunday
shape <- c(1, 1, 1, 1, 1, 2, 6, 25, 80, 100, 92, 78, 50, 58, 62, 48, 28, 14, 9,
           7, 5, 4, 2, 1)
week <- c(0.08, 1.35, 1.05, 1, 0.97, 0.88, 0.35)
growth <- 1 + 1.4 * seq_along(time) / length(time)
work <- !day %in% c(0, 6)
date <- as.Date(time)
nth <- ave(as.integer(!duplicated(date) & work), format(date, "%Y-%m"),
           FUN = cumsum)
due <- work & nth <= 2 & nth >= 1 & part$mday <= 5
mean_load <- 24 * shape[hour + 1] * week[day + 1] * growth * ifelse(due, 1.9, 1)
load <- data.frame(date = format(date), hour,
                   requests = rnbinom(length(time), mu = mean_load, size = 60))
save(load, "load.csv")

# releases.csv: 60 changes to the platform in 2023 --------------------------
# TRUTH: a large change goes wrong more often, and a trial on a copy halves it.
set.seed(2404)
r <- 60
releases <- data.frame(release = 1:r,
  date = sort(sample(seq(as.Date("2023-01-02"), as.Date("2023-12-22"), 1), r)))
releases$size <- one_of(c("small", "medium", "large"), r, prob = c(5, 3, 2))
releases$urgent <- as.integer(hit(r, 0.2))
releases$tried <- as.integer(hit(r, ifelse(releases$urgent == 1, 0.25, 0.7)))
releases$failed <- as.integer(hit(r,
  c(small = 0.10, medium = 0.26, large = 0.52)[releases$size] *
    ifelse(releases$tried == 1, 0.5, 1.25)))
releases$undone <- as.integer(releases$failed & hit(r, 0.6))
releases$date <- format(releases$date)
save(releases, "releases.csv")

# outages.csv: every time the platform stopped in 2023 ----------------------
# TRUTH: networks fail often and briefly, updates less often and for longer;
# what undoes a release is quicker than what repairs it.
set.seed(2405)
bad <- releases[releases$failed == 1, ]
stop_of <- function(k, cause, median, spread) data.frame(
  date = format(one_of(seq(as.Date("2023-01-01"), as.Date("2023-12-31"), 1), k)),
  hour = one_of(0:23, k, prob = 0.4 + shape / 60), cause,
  minutes = round(within(median * exp(rnorm(k, 0, spread)), 4, 3000)),
  release = NA)
outages <- rbind(
  stop_of(17, "network", 25, 0.7), stop_of(6, "power", 70, 0.8),
  stop_of(4, "server", 160, 0.7), stop_of(3, "too many requests", 95, 0.3),
  stop_of(1, "expired certificate", 640, 0),
  data.frame(date = bad$date, hour = one_of(c(9:16, 20:22), nrow(bad)),
             cause = "update", minutes = round(ifelse(bad$undone == 1,
               45, 190) * exp(rnorm(nrow(bad), 0, 0.5))),
             release = bad$release))
busy <- outages$cause == "too many requests"
outages$date[busy] <- c("2023-08-01", "2023-10-02", "2023-12-01") # reports due
outages$hour[busy] <- c(9, 9, 10)
# Minutes until somebody at the platform knew; often a caller told them.
outages$noticed <- round(within(outages$minutes * runif(nrow(outages), 0.05,
                                                        0.5), 1, 240))
outages$told_by <- ifelse(hit(nrow(outages), 0.55), "a caller", "an alarm")
outages <- outages[order(outages$date, outages$hour), ]
outages$outage <- seq_len(nrow(outages))
save(outages[c("outage", "date", "hour", "cause", "minutes", "noticed",
               "told_by", "release")], "outages.csv")

# rollout.csv: joining the platform, month by month, 2022 and 2023 ----------
# TRUTH: the pilot took five places that were better off. What a place sends
# depends on its hours online, trained staff and a technician, and sinks a
# little when the project team has moved on. Calls are many at first.
set.seed(2406)
ease <- scale(facilities$online)[, 1] + scale(trained / staff)[, 1] +
  1.2 * technician
pilot <- order(-(ease + rnorm(n, 0, 0.4)) - 5 * (kind == "health centre"))[1:5]
rest <- setdiff(order(km + rnorm(n, 0, 20)), pilot)
wave <- integer(n)
wave[pilot] <- 1L
wave[rest] <- rep(2:6, each = 23)
start <- c(1, 7, 10, 13, 16, 19)[wave]             # month, 1 is January 2022
never <- network == "none"
rows <- expand.grid(month = 1:24, facility = 1:n)
f <- rows$facility
since <- rows$month - start[f]
on <- since >= 0 & !never[f]
helped <- since < 3
skill <- 0.4 + 0.75 * ease[f] / 2 + 1.0 * helped - 0.03 * pmax(since - 3, 0) +
  rep(rnorm(n, 0, 0.5), each = 24) + 0.9 * (wave[f] == 1)
seen <- rpois(nrow(rows), visits[f] * 22)
sent <- ifelse(on, rbinom(nrow(rows), seen, plogis(skill)), NA)
rollout <- data.frame(facility = f,
  month = format(seq(as.Date("2022-01-01"), by = "month",
                     length.out = 24))[rows$month],
  wave = wave[f], connected = as.integer(on), visits = seen, sent,
  complete = ifelse(on, rbinom(nrow(rows), ifelse(on, sent, 0),
                               plogis(0.7 + 0.35 * ease[f])), NA),
  calls = ifelse(on, rpois(nrow(rows), 0.6 + 9 * exp(-since / 1.6) *
                             exp(-0.25 * ease[f])), NA))
save(rollout, "rollout.csv")

# costs.csv: an invented budget, in US$ of 2023 ------------------------------
costs <- read.csv(text = "
item,when,per,amount
Licence of the software,start,platform,0
Setting it up and adapting it,start,platform,240000
Moving the old records,start,facility,900
Computers and tablets,start,facility,2600
Network connection,start,facility,700
Backup power,start,facility,1500
First training,start,facility,1100
Machines or cloud,year,platform,65000
Team that keeps it running,year,platform,210000
Security and outside checks,year,platform,38000
Changes and new rules,year,platform,54000
Internet subscription,year,facility,420
Repairs and replacements,year,facility,780
Training of new staff,year,facility,450
Help desk,year,facility,360", strip.white = TRUE)
save(costs, "costs.csv")

# permits.csv: requests to use records, to an invented data office ----------
# TRUTH: more data sources take longer, and most of the waiting is before the
# request is complete and after the permit, not in the decision itself.
set.seed(2407)
a <- 240
permits <- data.frame(request = 1:a,
  received = sort(as.Date("2023-01-02") + sample(0:545, a, TRUE)))
permits$applicant <- one_of(c("university", "public body", "company"), a,
                            prob = c(6, 2.5, 1.5))
permits$purpose <- ifelse(permits$applicant == "university", "research",
  ifelse(permits$applicant == "public body",
         one_of(c("planning", "statistics"), a),
         one_of(c("research", "new product", "advertising", "insurance prices"),
                a, prob = c(3, 5, 1, 1))))
permits$sources <- 1 + rpois(a, 1.3)
gap <- function(m, s = 0.5) round(m * exp(rnorm(a, 0, s)))
permits$complete <- permits$received + gap(24 + 9 * permits$sources, 0.6)
permits$decided <- permits$complete + gap(38 + 5 * permits$sources, 0.35)
banned <- permits$purpose %in% c("advertising", "insurance prices")
given_up <- hit(a, 0.09) & !banned
permits$decision <- ifelse(banned, "refused", ifelse(given_up, "withdrawn",
                    ifelse(hit(a, 0.07), "refused", "granted")))
permits$complete[given_up] <- NA
permits$decided[given_up] <- NA
permits$opened <- as.Date(ifelse(permits$decision == "granted",
  permits$decided + gap(30 + 22 * permits$sources, 0.5), NA),
  origin = "1970-01-01")                 # the day the data could be used
permits$fee <- ifelse(permits$decision == "granted",
                      round((900 + 850 * permits$sources) *
                              exp(rnorm(a, 0, 0.25)), -1), NA) # euros
late <- as.Date("2024-12-31")
permits$opened[permits$opened > late] <- NA          # still waiting that day
for (v in c("received", "complete", "decided", "opened"))
  permits[[v]] <- format(permits[[v]])
permits[permits == "NA"] <- NA
save(permits, "permits.csv")

# apps.csv: forty programs in use in the province, all invented -------------
# `user` follows the four groups of the WHO classification of 2023: people,
# health workers, managers, data services. `own_list`: keeps its own list of
# patients. `until`: the year its money ends (empty: no end named).
apps <- read.csv(text = "
app,what,user,problem,own_list,until,downloads,active
1,reminders by text message to come for a vaccination,people,missed vaccinations,1,2024,0,5200
2,reminders to take tablets,people,tablets forgotten,1,2023,48000,1900
3,reading about pregnancy week by week,people,questions between visits,0,,120000,9400
4,counting steps,people,,1,,310000,22000
5,diary of blood pressure at home,people,pressure seen too seldom,1,2025,15000,2100
6,booking a visit,people,long queue at the desk,1,,64000,17500
7,asking a nurse by chat,people,far from a health centre,1,2024,22000,1300
8,finding the nearest open clinic,people,people travel to closed doors,0,2023,9000,400
9,reporting that a medicine has run out,people,medicines missing,0,2024,3100,90
10,breathing exercises for stress,people,,1,,85000,2600
11,looking at one's own laboratory results,people,results not collected,1,2025,12000,3900
12,electronic record of a hospital,health workers,paper records lost,1,,0,1450
13,electronic record of a health centre,health workers,paper records lost,1,2025,0,610
14,electronic record of a private clinic,health workers,paper records lost,1,,0,170
15,follow-up of tuberculosis,health workers,treatment broken off,1,2024,0,240
16,follow-up of HIV,health workers,treatment broken off,1,2025,0,130
17,follow-up of pregnancies,health workers,danger signs missed,1,2023,0,380
18,growth of children,health workers,poor growth seen late,1,2024,0,520
19,vaccinations given,health workers,missed vaccinations,1,2026,0,690
20,checklist for a sick child,health workers,steps left out,0,2024,0,150
21,asking a specialist about a photograph,health workers,no specialist nearby,1,2024,0,95
22,video visits,health workers,far from a health centre,1,2023,7000,60
23,dose calculator,health workers,wrong dose,0,,18000,740
24,laboratory orders and results,health workers,results late,1,,0,310
25,training videos for nurses,health workers,no time to travel to training,0,2024,0,820
26,referral letters,health workers,patients arrive without a letter,1,2025,0,270
27,stock of medicines,managers,medicines missing,0,2025,0,210
28,stock of vaccines and their temperature,managers,vaccines spoilt,0,2026,0,190
29,staff lists and holidays,managers,shifts not filled,0,,0,130
30,salaries,managers,late pay,0,,0,45
31,repair of equipment,managers,broken machines forgotten,0,2023,0,25
32,claims to the insurer,managers,late payment,1,,0,330
33,deaths and births,managers,deaths not counted,1,,0,160
34,ambulances,managers,ambulance too late,0,2024,0,40
35,monthly counts of diseases,data services,outbreaks seen late,0,2026,0,240
36,map of health centres,data services,nobody knows what is where,0,2023,0,15
37,dashboard for the governor,data services,,0,2024,0,6
38,passing records between hospitals,data services,story of the patient in pieces,1,2025,0,12
39,store of medical pictures,data services,pictures lost,1,,0,55
40,one sign-in for staff,data services,twelve passwords,0,2024,0,300
", strip.white = TRUE)
save(apps, "apps.csv")
