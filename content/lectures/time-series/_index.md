---
title: "Time Series"
date: 2021-04-03
weight: 80
params:
  kind: lecture
  subtitle: "What does yesterday know about tomorrow?"
  parts:
    - title: "Knowing the series"
      chapters:
        - dir: order
          question: "What do we lose if we shuffle the months?"
          data: [dengue, weekly-deaths]
        - dir: decomposition
          question: "Can we take a line apart without breaking it?"
          data: [weekly-deaths, dengue]
          simulated: "a series with a known trend and season"
        - dir: stationarity
          question: "Two lines rise together. Must they have anything to do with each other?"
          data: [co2]
          simulated: "lines made by tossing coins, and walks and series built from random surprises"
          invented: "eight numbers in two orders"
    - title: "Models with a memory"
      chapters:
        - dir: arima
          question: "How does a series remember?"
          data: [dengue, co2]
          simulated: "series with a known echo or ripple"
          invented: "a clinic with ten visits more than expected"
        - dir: smoothing
          question: "How much should last week count against last year?"
          data: [weekly-deaths]
        - dir: scoring
          question: "When is a forecast with a range any good?"
          data: [dengue, weekly-deaths]
          simulated: "months drawn from a bell curve"
          invented: "a forecaster who games the ranges"
    - title: "What moves the series"
      chapters:
        - dir: regression
          question: "Does the rain of March tell us about the fever of May?"
          data: [dengue, climate]
          simulated: "pairs of series that have nothing to do with each other"
        - dir: counts
          question: "What if the whole week holds seven patients?"
          data: [reports, villages]
          simulated: "weekly counts with a known share of last week"
        - dir: exposure
          question: "How many days does a hot day last?"
          data: [chicago]
          simulated: "deaths to go with Chicago's real temperatures"
    - title: "What changed the series"
      chapters:
        - dir: intervention
          question: "Did the law do it, or was it coming anyway?"
          data: [seatbelts]
          simulated: "20,000 versions of 23 months without the law"
        - dir: excess
          question: "How do you count deaths that should not have happened?"
          data: [weekly-deaths]
          simulated: "4,000 pasts and futures without a pandemic"
    - title: "Beyond one line"
      chapters:
        - dir: state-space
          question: "Can we follow something that we never see?"
          data: [dengue, weekly-deaths]
          simulated: "100 months at a clinic"
        - dir: many
          question: "Do thirty-three series know more than one?"
          data: [dengue, climate]
          simulated: "two districts, and rain over two valleys"
        - dir: practice
          question: "What do we tell the hospital, and when do we refuse?"
          data: [dengue]
          simulated: "20,000 versions of 2025"
          invented: "a late report that leaves December 2024 only 70% complete"
---

The hospital wants to know how many beds to keep free, and the health officer has ten
years of numbers in the order in which they came. Fourteen chapters go from what that order
is worth to a forecast on one page.
