---
title: "Time Series"
date: 2021-04-03
weight: 70
params:
  kind: lecture
  subtitle: "What does yesterday know about tomorrow?"
  parts:
    - title: "Knowing the series"
      chapters:
        - dir: order
          question: "What do we lose if we shuffle the months?"
        - dir: decomposition
          question: "Can we take a line apart without breaking it?"
        - dir: stationarity
          question: "Two lines rise together. Must they have anything to do with each other?"
    - title: "Models with a memory"
      chapters:
        - dir: arima
          question: "How does a series remember?"
        - dir: smoothing
          question: "How much should last week count against last year?"
        - dir: scoring
          question: "When is a forecast with a range any good?"
    - title: "What moves the series"
      chapters:
        - dir: regression
          question: "Does the rain of March tell us about the fever of May?"
        - dir: counts
          question: "What if the whole week holds seven patients?"
        - dir: exposure
          question: "How many days does a hot day last?"
    - title: "What changed the series"
      chapters:
        - dir: intervention
          question: "Did the law do it, or was it coming anyway?"
        - dir: excess
          question: "How do you count deaths that should not have happened?"
    - title: "Beyond one line"
      chapters:
        - dir: state-space
          question: "Can we follow something that we never see?"
        - dir: many
          question: "Do thirty-three series know more than one?"
        - dir: practice
          question: "What do we tell the hospital, and when do we refuse?"
---

The hospital wants to know how many beds to keep free, and the health officer has ten
years of numbers in the order in which they came. Fourteen chapters go from what that order
is worth to a forecast on one page. You can start here without R or statistics; the R code
behind every number is one click away, and every chapter has slides.
