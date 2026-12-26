# The Markov model of the health economics course. The lecture "A Thousand
# Patients Who Do Not Exist" builds it step by step; later lectures load it:
#
#   source("../../data/model.R", chdir = TRUE)
#
# Three states: stable, after a heart attack, dead. Cycles of one year, from
# age 55 to 100. The programme lasts `years` years; its effect stops with it.
# Money is US$, costs and QALYs are discounted at 3%.
inputs <- read.csv("model-inputs.csv")
base <- setNames(as.list(inputs$value), inputs$name)
lifetable <- subset(read.csv("lifetable.csv"), sex == "both")

run_model <- function(p = base, programme = FALSE, years = 3,
                      start = 55, stop = 100, discount = 0.03) {
  cycles <- stop - start
  now <- c(stable = 1, after = 0, dead = 0)
  trace <- matrix(now, cycles + 1, 3, byrow = TRUE,
                  dimnames = list(NULL, names(now)))
  events <- numeric(cycles)
  for (t in 1:cycles) {
    m <- lifetable$m[findInterval(start + t - 1, lifetable$age)]
    treated <- programme && t <= years
    rate <- p$rate_event * if (treated) p$hr_event else 1
    # Rates of leaving the stable state compete; turn them into probabilities.
    out <- rate + m * p$smr_stable
    leave <- 1 - exp(-out)
    attack <- leave * rate / out
    die_after <- 1 - exp(-m * p$smr_after)
    move <- rbind(
      stable = c(1 - leave, attack * (1 - p$p_fatal),
                 leave - attack * (1 - p$p_fatal)),
      after = c(0, 1 - die_after, die_after),
      dead = c(0, 0, 1))
    events[t] <- now[["stable"]] * attack
    now[] <- drop(now %*% move)
    trace[t + 1, ] <- now
  }
  # Half-cycle correction: people move in the middle of a year, on average.
  mid <- (trace[-1, ] + trace[-(cycles + 1), ]) / 2
  alive <- mid[, 1] + mid[, 2]
  treated <- programme * (seq_len(cycles) <= years)
  weight <- 1 / (1 + discount)^(seq_len(cycles) - 0.5)
  cost <- mid[, 1] * p$c_stable + mid[, 2] * p$c_after +
    events * p$c_event + treated * alive * p$c_programme
  qaly <- mid[, 1] * p$u_stable + mid[, 2] * p$u_after +
    treated * alive * p$u_gain
  list(cost = sum(weight * cost), qaly = sum(weight * qaly),
       life_years = sum(alive), trace = trace, events = events,
       yearly_cost = cost)
}

compare <- function(p = base, ...) {
  with_it <- run_model(p, programme = TRUE, ...)
  without <- run_model(p, programme = FALSE, ...)
  c(cost = with_it$cost - without$cost, qaly = with_it$qaly - without$qaly)
}

# One random draw of every input, for the probabilistic analysis.
draw_inputs <- function() {
  one <- function(value, se, dist) switch(dist,
    normal = rnorm(1, value, se),
    lognormal = value * exp(rnorm(1, 0, se)), # se on the log scale
    gamma = rgamma(1, (value / se)^2, value / se^2),
    beta = {
      size <- value * (1 - value) / se^2 - 1
      rbeta(1, value * size, (1 - value) * size)
    })
  setNames(Map(one, inputs$value, inputs$se, inputs$dist), inputs$name)
}
