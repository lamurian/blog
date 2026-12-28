# Draws the covers of the fourteen courses, assets/illustrations/<course>.svg,
# most of them from the data of the lectures. Run from the root of the
# repository: mise run covers.
# They are illustrations, not charts: no text, ticks, legends or grids.
library(ggplot2)

# The site's colours, from assets/css/tokens.css.
dark <- "#161c26"   # charcoal-900
mid <- "#484d54"    # charcoal-700
deep <- "#2f353d"   # charcoal-800: not in tokens.css, halfway from 700 to 900
muted <- "#686c72"  # charcoal-600
grey <- "#8d8f93"   # charcoal-400
accent <- "#0abdc3" # turquoise
pale <- "#dadbdb"   # charcoal-200

# One canvas for all, in points, 3:2. Shapes stay inside the margins.
width <- 432
height <- 288
left <- 30
right <- width - left
bottom <- 30
top <- height - bottom
dot <- 7      # diameter of a dot
thin <- 2.4   # stroke of rules and rings
thick <- 5    # stroke of the lines that matter
halo <- 22    # diameter of the ring round the one that matters

# ggplot2's sizes and line widths, from points.
gg <- function(pt) pt / (.pt * 0.75)

dots <- function(d, colour, diameter = dot)
  geom_point(aes(x, y), d, shape = 16, stroke = 0, colour = colour,
             size = gg(diameter))
rings <- function(d, colour, diameter)
  geom_point(aes(x, y), d, shape = 1, stroke = thin / (96 / 25.4 * 0.375),
             colour = colour, size = gg(diameter - thin))
# The one that matters: a larger dot in a ring, cleared of what lies under it.
picked <- function(d) list(dots(d, "white", halo), dots(d, accent, dot * 1.5),
                           rings(d, accent, halo))
strokes <- function(d, colour, weight)
  geom_path(aes(x, y, group = g), transform(d, g = if ("g" %in% names(d))
    d$g else 1), colour = colour, linewidth = gg(weight),
    lineend = "round", linejoin = "round")
rule <- function(x, y, xend = x, yend = y)
  strokes(data.frame(x = c(x, xend), y = c(y, yend)), grey, thin)

draw <- function(name, ...) {
  plot <- ggplot() + list(...) +
    coord_cartesian(xlim = c(0, width), ylim = c(0, height),
                    expand = FALSE, clip = "off") +
    theme_void() +
    theme(plot.margin = margin(0, 0, 0, 0))
  svglite::svglite(file.path("assets", "illustrations", paste0(name, ".svg")),
                   width = width / 72, height = height / 72,
                   bg = "transparent")
  print(plot)
  invisible(dev.off())
}

# Numbers in the range of the data, moved to the range of the canvas.
to <- function(x, from, onto)
  onto[1] + (x - from[1]) / diff(from) * diff(onto)

data_file <- function(file) file.path("content", "lectures", "data", file)
heart <- read.csv(data_file("heart.csv"))

# Biostatistics ------------------------------------------------------------
# 303 patients stacked by cholesterol. The one at 564 stands apart.
bins <- 46
span <- range(heart$chol)
bin <- round(to(sort(heart$chol), span, c(0, bins)))
stack <- data.frame(
  x = to(bin, c(0, bins), c(left + dot / 2, right - halo / 2)),
  y = (ave(bin, bin, FUN = seq_along) - 1))
base <- bottom + halo / 2 + 3
stack$y <- base + stack$y * min(8.2, (top - dot / 2 - base) / max(stack$y))
alone <- stack[nrow(stack), ]
draw("biostatistics",
  rule(left, base - halo / 2 - 3, right),
  dots(stack[-nrow(stack), ], mid),
  picked(alone))

# Statistics ---------------------------------------------------------------
# Samples of 25 patients, a 90% confidence interval for the average cholesterol
# from each, and the average of all 303. Ten samples, and one interval misses,
# which is what 90% promises on average.
set.seed(2379)
samples <- 10
drawn <- t(replicate(samples, {
  x <- sample(heart$chol, 25)
  c(mean(x), t.test(x, conf.level = 0.9)$conf.int)
}))
truth <- mean(heart$chol)
reach <- max(abs(drawn - truth)) * c(-1, 1) + truth
across <- function(value) to(value, reach, c(left + dot, right - dot))
level <- to(seq_len(samples), c(1, samples), c(bottom + 6, top - 6))
interval <- function(i) data.frame(
  x = as.vector(t(across(drawn[i, 2:3, drop = FALSE]))),
  y = rep(level[i], each = 2), g = rep(i, each = 2))
misses <- which(drawn[, 2] > truth | drawn[, 3] < truth)
stopifnot(length(misses) == 1)
catches <- setdiff(seq_len(samples), misses)
draw("statistics",
  strokes(data.frame(x = across(truth), y = c(bottom - 6, top + 6)), muted, thin),
  strokes(interval(catches), muted, thick),
  dots(data.frame(x = across(drawn[catches, 1]), y = level[catches]), muted,
       dot * 2),
  strokes(interval(misses), accent, thick * 1.7),
  dots(data.frame(x = across(drawn[misses, 1]), y = level[misses]), accent,
       dot * 2.8))

# Artificial intelligence --------------------------------------------------
# Patients with disease (dots) and without (rings), by highest heart rate and
# ST depression, and the boundary of a logistic regression fitted to all of
# them. The label in heart.csv is reversed.
heart$disease <- heart$target == 0
heart$depression <- sqrt(heart$oldpeak) # spreads the many small values
model <- glm(disease ~ thalach + depression, binomial, heart)
rates <- range(heart$thalach)
depths <- range(heart$depression)
place <- function(thalach, depression) data.frame(
  x = to(thalach, rates, c(left + dot, right - dot)),
  y = to(depression, depths, c(bottom + dot, top - dot)))
patient <- place(heart$thalach, heart$depression)
# Where the model gives one half: depression for each heart rate.
b <- coef(model)
rate <- seq(rates[1], rates[2], length.out = 200)
edge <- place(rate, -(b[1] + b[2] * rate) / b[3])
edge <- edge[edge$y >= bottom & edge$y <= top, ]
# Only patients who do not crowd one already drawn.
set.seed(1)
shown <- logical(nrow(patient))
for (i in sample(nrow(patient))) {
  away <- sqrt((patient$x[shown] - patient$x[i])^2 +
                 (patient$y[shown] - patient$y[i])^2)
  shown[i] <- all(away >= 1.45 * dot)
}
draw("artificial-intelligence",
  rings(patient[!heart$disease & shown, ], grey, dot - 0.4),
  dots(patient[heart$disease & shown, ], accent),
  strokes(edge, dark, thick))

# Data visualization -------------------------------------------------------
# A plain bar that comes apart, towards its end, into the patients it stands
# for. The solid part holds 14 rows of the first 14 columns; every other
# patient is a dot.
set.seed(8)
rows <- 14
pitch <- 8.8
solid <- 14
loose <- nrow(heart) - rows * solid
column <- (seq_len(loose) - 1) %/% rows
row <- (seq_len(loose) - 1) %% rows
far <- column / max(column) # 0 at the bar, 1 at the far end
x0 <- left + solid * pitch
centre <- height / 2
crumbs <- data.frame(
  x = x0 + pitch / 2 + column * pitch + far^1.6 * 165 +
    rnorm(loose, 0, 1.5 + 13 * far),
  y = centre + (row - (rows - 1) / 2) * pitch * (1 + 0.5 * far) +
    rnorm(loose, 0, 1.5 + 13 * far))
crumbs$x <- pmin(pmax(crumbs$x, x0 + dot), right - dot / 2)
crumbs$y <- pmin(pmax(crumbs$y, bottom + dot / 2), top - dot / 2)
half <- rows * pitch / 2
# Picked out: of the patients furthest from the bar, the one with most room.
room <- as.matrix(dist(crumbs))
diag(room) <- Inf
one <- which.max(apply(room, 1, min) * (far > 0.8 & crumbs$x < right - halo))
draw("data-visualization",
  annotate("rect", xmin = left, xmax = x0, ymin = centre - half,
           ymax = centre + half, fill = mid),
  dots(crumbs[-one, ], mid),
  picked(crumbs[one, ]),
  rule(left, bottom, yend = top))

# Health economics ---------------------------------------------------------
# Extra cost against extra health in the SIMULATED trial, bootstrapped.
trial <- read.csv(data_file("trial.csv"), na.strings = "",
  colClasses = c(eq_0 = "character", eq_6 = "character",
                 eq_12 = "character"))
values <- read.csv(data_file("eq5d.csv"))
utility <- function(answers) {
  loss <- sapply(1:5, function(d) {
    level <- as.integer(substr(answers, d, d))
    values$loss[5 * (d - 1) + level]
  })
  1 - rowSums(loss)
}
trial$u_0 <- utility(trial$eq_0)
trial$u_6 <- utility(trial$eq_6)
trial$u_12 <- utility(trial$eq_12)
# from death on, the utility is 0
trial$u_6[trial$died == 1 & trial$death_month < 6] <- 0
trial$u_12[trial$died == 1 & trial$death_month < 12] <- 0
trial$qaly <- with(trial, (u_0 + 2 * u_6 + u_12) / 4)
trial$cost <- with(trial, 4 * sessions + 15 * visits + 60 * nights)

full <- trial[!is.na(trial$qaly) & !is.na(trial$cost), ]
arms <- split(full[c("qaly", "cost")], full$arm)
extra <- function(programme, usual)
  colMeans(programme) - colMeans(usual)
set.seed(12)
cloud <- t(replicate(260, extra(
  arms$programme[sample(nrow(arms$programme), replace = TRUE), ],
  arms$usual[sample(nrow(arms$usual), replace = TRUE), ])))
estimate <- extra(arms$programme, arms$usual)
# Zero, where the axes cross, is inside the margins with the whole cloud.
qalys <- range(cloud[, "qaly"], -0.3 * max(cloud[, "qaly"]))
costs <- range(cloud[, "cost"], -0.12 * max(cloud[, "cost"]))
onto <- function(qaly, cost) data.frame(
  x = to(qaly, qalys, c(left, right - dot)),
  y = to(cost, costs, c(bottom, top - dot)))
zero <- onto(0, 0)
draw("health-economics",
  rule(left, zero$y, right),
  rule(zero$x, bottom, yend = top),
  dots(onto(cloud[, "qaly"], cloud[, "cost"]), mid),
  picked(onto(estimate[["qaly"]], estimate[["cost"]])))

# Statistics in psychology -------------------------------------------------
# PHQ-9 scores over 12 weeks in the SIMULATED therapy trial: a few patients,
# and the average of each arm.
therapy <- read.csv(data_file("therapy.csv"))
set.seed(5)
# Patients seen to the end, whose scores stay inside the picture.
ends <- tapply(therapy$phq, therapy$patient, max)
starts <- tapply(therapy$phq, therapy$patient, min)
inside <- names(ends)[which(starts >= 2 & ends <= 19)]
few <- therapy[therapy$patient %in% sample(inside, 11), ]
average <- aggregate(phq ~ week + arm, therapy, mean)
scores <- function(week, phq) data.frame(
  x = to(week, c(0, 12), c(left + dot, right - dot)),
  y = to(phq, c(1, 19), c(bottom, top)))
path <- function(d, g) transform(scores(d$week, d$phq), g = g)
counselling <- average[average$arm == "counselling", ]
calls <- average[average$arm == "calls", ]
draw("psychological-statistics",
  rule(left, bottom - 4, right),
  strokes(path(few, few$patient), pale, thin),
  strokes(path(calls, 1), dark, thick),
  strokes(path(counselling, 1), accent, thick),
  dots(scores(calls$week, calls$phq), dark, dot * 1.5),
  dots(scores(counselling$week, counselling$phq), accent, dot * 1.5))

# Community epidemiology ---------------------------------------------------
# One square for each of the 96 villages of the SIMULATED district. The darker
# ones are thirty drawn by lot, as for a survey. One of those, not at the edge,
# is picked out.
villages <- read.csv(data_file("villages.csv"))
set.seed(6)
across <- 12
down <- nrow(villages) / across
cell <- min((right - left) / across, (top - bottom) / down)
column <- (villages$village - 1) %% across + 1
row <- (villages$village - 1) %/% across + 1
square <- data.frame(x = width / 2 + cell * (column - (across + 1) / 2),
                     y = height / 2 - cell * (row - (down + 1) / 2))
drawn <- sample(nrow(square), 30)
inner <- column > 2 & column < across - 1 & row > 2 & row < down - 1
one <- drawn[inner[drawn]][1]
square$colour <- pale
square$colour[drawn] <- grey
square$colour[one] <- accent
draw("community-epidemiology",
  geom_tile(aes(x, y), square, fill = square$colour, colour = NA,
            width = cell - 5, height = cell - 5))

# Time series --------------------------------------------------------------
# Reported dengue in Indonesia by month, on a log scale, and the last year in
# the colour that matters. Two months are blank in the source: the line breaks.
dengue <- read.csv(data_file("dengue.csv"))
months <- aggregate(cases ~ year + month, dengue, sum, na.action = na.pass)
months <- months[order(months$year, months$month), ]
index <- seq_len(nrow(months))
waves <- data.frame(
  x = to(index, range(index), c(left, right - dot)),
  y = to(log(months$cases), range(log(months$cases), na.rm = TRUE),
         c(bottom + 14, top - dot)),
  g = cumsum(is.na(months$cases)))
last <- index > max(index) - 12
now <- waves[last | c(last[-1], FALSE), ]
seen <- !is.na(waves$y)
draw("time-series",
  rule(left, bottom - 4, right),
  strokes(waves[seen & !last, ], muted, thick),
  strokes(now, accent, thick * 1.4),
  dots(now[nrow(now), ], accent, dot * 2.2))

# Survival -----------------------------------------------------------------
# Kaplan-Meier curves of the German breast cancer study: how many are alive and
# without a return of the cancer, with hormone treatment (accent) and without.
# Thirty patients of each group drawn by lot, so that single steps show; the
# draw has the hazard ratio of all 686, 0.69. An upright mark is a patient still
# well when last seen.
library(survival)
set.seed(275)
drawn <- c(sample(which(gbsg$hormon == 1), 30),
           sample(which(gbsg$hormon == 0), 30))
curve_of <- function(hormone)
  survfit(Surv(rfstime, status) ~ 1,
          gbsg[intersect(drawn, which(gbsg$hormon == hormone)), ])
treated <- curve_of(1)
untreated <- curve_of(0)
watched <- 2400 # days; few were watched for longer
day <- function(t) to(t, c(0, watched), c(left, right))
height_of <- function(p) to(p, c(0, 1), c(bottom, top - 6))
steps <- function(f) {
  t <- f$time[f$n.event > 0 & f$time < watched]
  p <- f$surv[f$n.event > 0 & f$time < watched]
  end <- min(watched, max(f$time))
  data.frame(x = day(c(0, rep(t, each = 2), end)),
             y = height_of(c(1, 1, rep(p, each = 2))[seq_len(2 * length(t) + 2)]))
}
marks <- function(f) {
  at <- which(f$n.censor > 0 & f$time < watched)
  # only marks that do not crowd the one before
  at <- at[c(TRUE, diff(day(f$time[at])) > 7)]
  data.frame(x = rep(day(f$time[at]), each = 2),
             y = rep(height_of(f$surv[at]), each = 2) + c(-8, 8),
             g = rep(at, each = 2))
}
draw("survival-analysis",
  rule(left, bottom - 4, yend = top),
  rule(left, bottom - 4, right),
  strokes(marks(untreated), muted, thin),
  strokes(steps(untreated), muted, thick),
  strokes(marks(treated), accent, thin),
  strokes(steps(treated), accent, thick * 1.4))

# Causal inference ---------------------------------------------------------
# A causal diagram: the SIMULATED walking group of causal-inference/diagrams, without the
# home cuff and what leads to it. The final one is picked out: the extra visit,
# to which both the walking and the blood pressure lead, and nothing follows.
node <- 36 # diameter
things <- data.frame(
  row.names = c("distance", "age", "salt", "walk", "pressure", "weight",
                "visit"),
  x = c(52, 216, 380, 116, 316, 216, 216),
  y = c(240, 240, 240, 164, 164, 114, 48))
leads <- read.table(header = TRUE, text = "
  from      to
  distance  walk
  age       walk
  age       pressure
  salt      pressure
  walk      pressure
  walk      weight
  weight    pressure
  walk      visit
  pressure  visit")
# Arrows stop a little short of the nodes.
arrows <- function(from, onto, colour, gap = node / 2 + 5) {
  far <- sqrt((onto$x - from$x)^2 + (onto$y - from$y)^2)
  dx <- gap * (onto$x - from$x) / far
  dy <- gap * (onto$y - from$y) / far
  geom_segment(aes(x, y, xend = xend, yend = yend),
    data.frame(x = from$x + dx, y = from$y + dy,
               xend = onto$x - dx, yend = onto$y - dy),
    colour = colour, linewidth = gg(thin * 1.3), lineend = "butt",
    linejoin = "mitre",
    arrow = arrow(angle = 26, length = unit(11, "pt"), type = "closed"))
}
draw("causal-inference",
  arrows(things[leads$from, ], things[leads$to, ], muted),
  dots(things[rownames(things) != "visit", ], muted, node),
  dots(things["visit", ], accent, node))

# Bayesian statistics ------------------------------------------------------
# What we believe about the share of patients with heart disease after 0, 5,
# 20, 60 and all 302 different patients: the curve narrows and settles.
set.seed(9)
patients <- unique(read.csv(data_file("heart.csv")))
sick <- sample(patients$target == 0)
after <- c(0, 5, 20, 60, length(sick))
share <- seq(0, 1, length.out = 400)
belief <- lapply(after, function(n)
  dbeta(share, 2 + sum(sick[seq_len(n)]), 4 + n - sum(sick[seq_len(n)])))
peak <- max(unlist(belief))
hill <- function(i) data.frame(
  x = to(share, c(0, 1), c(left, right)),
  y = to(belief[[i]], c(0, peak), c(bottom + 3, top)))
draw("bayesian-statistics",
  strokes(hill(1), pale, thick),
  strokes(hill(2), grey, thick),
  strokes(hill(3), muted, thick),
  strokes(hill(4), dark, thick),
  strokes(hill(5), accent, thick * 1.4),
  rule(left, bottom - 2, right))

# Health informatics and interoperability ----------------------------------
# A SIMULATED small-world network (Watts and Strogatz): places on a ring, each
# tied to its four nearest, and one tie in eight moved to a place far away. The
# shortest way between two places on opposite sides is picked out.
set.seed(3)
places <- 26
near <- data.frame(from = rep(seq_len(places), each = 2), step = 1:2)
near$to <- (near$from + near$step - 1) %% places + 1
apart <- function(a, b) pmin(abs(a - b), places - abs(a - b))
tied <- matrix(FALSE, places, places)
tied[cbind(c(near$from, near$to), c(near$to, near$from))] <- TRUE
for (i in sample(nrow(near), round(nrow(near) / 8))) {
  a <- near$from[i]
  far <- which(!tied[a, ] & apart(a, seq_len(places)) > places / 5)
  b <- far[sample.int(length(far), 1)]
  tied[a, near$to[i]] <- tied[near$to[i], a] <- FALSE
  tied[a, b] <- tied[b, a] <- TRUE
}
# The shortest way from one place to another, found ring by ring.
way <- function(from, to) {
  before <- rep(NA, places)
  before[from] <- from
  edge <- from
  while (is.na(before[to]) && length(edge)) {
    reached <- integer()
    for (a in edge) for (b in which(tied[a, ] & is.na(before))) {
      before[b] <- a
      reached <- c(reached, b)
    }
    edge <- reached
  }
  if (is.na(before[to])) return(integer())
  path <- to
  while (path[1] != from) path <- c(before[path[1]], path)
  path
}
routes <- lapply(seq_len(places / 2), function(a) way(a, a + places / 2))
stopifnot(lengths(routes) > 0)
# Of the ways with a long tie, the first with the most places, six at most.
long <- vapply(routes, function(r) any(apart(r[-1], r[-length(r)]) > 2), NA)
stops <- ifelse(long & lengths(routes) <= 6, lengths(routes), 0)
route <- routes[[which.max(stops)]]
stopifnot(length(route) >= 4, max(stops) > 0)

turn <- 2 * pi * (seq_len(places) - 1) / places + runif(places, -0.08, 0.08)
# Every second place stands further in, so that short ties have room.
reach <- rep(c(1, 0.74), length.out = places) * runif(places, 0.88, 1)
place <- data.frame(
  x = width / 2 + reach * cos(turn) * (right - left - 22) / 2,
  y = height / 2 + reach * sin(turn) * (top - bottom - 22) / 2)
links <- rowSums(tied)
place$size <- 8 + 18 * (links - min(links)) / diff(range(links)) *
  runif(places, 0.7, 1)
# A tie bends a little towards the middle.
tie <- function(a, b, g) {
  t <- seq(0, 1, length.out = 30)
  x <- place$x[c(a, b)]
  y <- place$y[c(a, b)]
  cx <- mean(x) + 0.12 * (width / 2 - mean(x))
  cy <- mean(y) + 0.12 * (height / 2 - mean(y))
  data.frame(x = (1 - t)^2 * x[1] + 2 * t * (1 - t) * cx + t^2 * x[2],
             y = (1 - t)^2 * y[1] + 2 * t * (1 - t) * cy + t^2 * y[2], g = g)
}
ties <- which(tied & upper.tri(tied), arr.ind = TRUE)
on_way <- paste(pmin(route[-1], route[-length(route)]),
                pmax(route[-1], route[-length(route)]))
others <- ties[!paste(ties[, 1], ties[, 2]) %in% on_way, ]
others <- others[sample(nrow(others)), ]
# Most ties are pale, and the darker the fewer.
shades <- c(pale, grey, muted, deep)
shade <- cut(seq_len(nrow(others)) / nrow(others), c(0, 0.45, 0.8, 0.94, 1),
             labels = FALSE)
stopifnot(diff(tabulate(shade)) < 0)
weight <- runif(nrow(others), 1, 5)
draw("interoperability",
  lapply(seq_len(nrow(others)), function(i)
    strokes(tie(others[i, 1], others[i, 2], 1), shades[shade[i]], weight[i])),
  lapply(seq_along(route)[-1], function(i)
    strokes(tie(route[i - 1], route[i], 1), accent, 5)),
  lapply(seq_len(places), function(i)
    dots(place[i, ], if (i %in% route) accent else muted, place$size[i])))

# Digital health systems and infrastructure --------------------------------
# A mosaic, not data: solid at the foot, looser with every row, and loose tiles
# at the top. Five are picked out by chance: one loose, four of the solid rows.
set.seed(6)
tile <- 12.4
pitch <- 15.5
rows <- expand.grid(i = 1:24, j = 1:9)
kept <- c(1, 1, 1, 0.96, 0.88, 0.74, 0.56, 0.36, 0.2)[rows$j]
rows <- rows[runif(nrow(rows)) < kept, ]
wall <- data.frame(x = width / 2 + (rows$i - 12.5) * pitch,
                   y = bottom + tile / 2 + (rows$j - 1) * pitch)
fixed <- nrow(wall)
floor_loose <- bottom + 8 * pitch
while (nrow(wall) < fixed + 24) {  # off the grid, fewer the higher, none touch
  one <- data.frame(x = runif(1, left + tile, right - tile),
                    y = floor_loose + (top - floor_loose - tile / 2) *
                      rbeta(1, 1, 1.35))
  if (all(pmax(abs(wall$x - one$x), abs(wall$y - one$y)) > pitch + 1))
    wall <- rbind(wall, one)
}
repeat {  # five that do not crowd each other
  chosen <- c(sample((fixed + 1):nrow(wall), 1),
              sample(which(wall$y < bottom + 5 * pitch), 4))
  if (min(dist(wall[chosen, ])) > 3 * pitch) break
}
tiles <- function(d, colour)
  geom_tile(aes(x, y), d, width = tile, height = tile, fill = colour)
draw("digital-health", tiles(wall[-chosen, ], grey), tiles(wall[chosen, ], accent))

# Health systems and policy analysis ---------------------------------------
# Where the money of Indonesia's government went in 2023, to scale: what comes
# in on the left, what it is spent on to the right, health picked out. General
# government, trillion rupiah, from the IMF's Government Finance Statistics
# (revenue, and expenditure by function), read through DBnomics:
# https://db.nomics.world/IMF/GFSR and https://db.nomics.world/IMF/GFSCOFOG,
# series A.ID.S13.XDC.*. `col` is the column and `y` the top of a bar.
money <- read.table(header = TRUE, row.names = 1, text = "
  name     col   y   value
  goods      0 244 1188.366
  income     0 182 1061.234
  property   0 118  112.039
  trade      0  88   87.392
  tax        1 216 2449.031
  other      1  88 1068.297
  all        2 204 3517.328
  state      3 222 2214.007
  people     3 112 1303.321
  run        4 240 1811.300
  safe       4 146  402.707
  learn      4 104 1002.156
  health     4   0  301.165
  general    5 258 1171.305
  economy    5 192  600.874
  nature     5 149   39.121
  order      5 124  231.226
  defence    5  96  171.481")
# property: with other taxes. other: revenue that is no tax, grants, borrowing.
# learn: education, social protection, housing, culture.
bar <- 13
money$high <- money$value * 120 / money["all", "value"]
money["health", "y"] <- bottom + money["health", "high"]
money$x <- left + money$col * (right - left - bar) / 5
flows <- data.frame(
  from = c("goods", "income", "property", "trade", "tax", "other", "all", "all",
           "state", "state", "people", "people", "run", "run", "run", "safe",
           "safe"),
  to = c("tax", "tax", "tax", "tax", "all", "all", "state", "people", "run",
         "safe", "learn", "health", "general", "economy", "nature", "order",
         "defence"))
flows$high <- pmin(money[flows$from, "high"], money[flows$to, "high"])
# Flows leave and reach a bar one below the other, in the order above.
above <- function(high, bar) ave(high, bar, FUN = function(h) cumsum(h) - h)
flows$start <- money[flows$from, "y"] - above(flows$high, flows$from)
flows$end <- money[flows$to, "y"] - above(flows$high, flows$to)
stream <- function(f) {
  t <- seq(0, 1, length.out = 60)
  y <- f$start + (f$end - f$start) * t^2 * (3 - 2 * t)
  x <- to(t, c(0, 1), c(money[f$from, "x"] + bar - 0.2, money[f$to, "x"] + 0.2))
  geom_polygon(aes(x, y), data.frame(x = c(x, rev(x)), y = c(y, rev(y - f$high))),
               fill = if (f$to == "health") accent else grey)
}
draw("health-systems",
  lapply(seq_len(nrow(flows)), function(i) stream(flows[i, ])),
  geom_rect(aes(xmin = x, xmax = x + bar, ymin = y - high, ymax = y), money,
            fill = ifelse(rownames(money) == "health", accent, muted)))
