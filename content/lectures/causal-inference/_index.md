---
title: "Causal Inference"
date: 2022-04-30
weight: 100
aliases:
  - /lectures/causal/
params:
  kind: lecture
  subtitle: "Would it have happened anyway?"
  coverNote: "The picture is drawn from an invented example."
  parts:
    - title: "Asking the question"
      chapters:
        - dir: question
          question: "What exactly are we asking when we ask why?"
          data: [clinic, isis2, nhefs]
        - dir: diagrams
          question: "Which columns must we hold still, and which must we leave alone?"
          data: [cohort]
          simulated: "three small worlds of 600 points and 4,000 people who live by rules that we wrote"
          invented: "400 people with and without a home cuff, counted by hand"
        - dir: selection
          question: "Can the people who are not in the table change the answer?"
          data: [cohort]
          simulated: "a town of 1,000,000 people and programmes of weekly visits for invented heart patients"
    - title: "Making groups alike"
      chapters:
        - dir: matching
          question: "Can we find each patient's double?"
          data: [jobs]
          simulated: "400 studies in which we know the truth"
        - dir: overlap
          question: "What if one kind of patient always gets the treatment?"
          data: [cohort, nhefs]
          simulated: "patients of whom the sicker are likelier to get a medicine"
        - dir: robust
          question: "May a machine choose the model, if we only want one number?"
          data: [nhefs]
          simulated: "100 studies of 1,000 people each"
    - title: "Borrowing a lottery"
      chapters:
        - dir: instruments
          question: "What does a treatment do in those who actually take it?"
          data: [vitamin-a]
          simulated: "patients and gene variants with a known truth"
        - dir: threshold
          question: "Can a birthday be an experiment?"
          data: [meps]
          simulated: "people whose truth we wrote ourselves"
        - dir: differences
          question: "What would have happened to California without the new question?"
          data: [donors]
          simulated: "a country of 20 states over 12 quarters"
        - dir: synthetic
          question: "Can we build the comparison that does not exist?"
          data: [tobacco]
          simulated: "39 states over 31 years, one of them with a law"
    - title: "Treatment over time"
      chapters:
        - dir: target-trial
          question: "Can we copy a trial out of old records?"
          data: [clinic]
        - dir: time-varying
          question: "What if today's treatment depends on yesterday's result?"
          data: [clinic]
          invented: "two tables of two visits with round numbers"
    - title: "How far to trust it"
      chapters:
        - dir: heterogeneity
          question: "Does it work better for some patients than for others?"
          data: [ghana]
          simulated: "two trials of a tablet in 6,000 people"
          invented: "two risks of stroke, to show what a ratio does"
        - dir: sensitivity
          question: "How wrong would we have to be?"
          data: [nhefs, jobs, cohort, smoking-weight]
          simulated: "a clinic of 100,000 older people with a tonic that does nothing, and smokers with a hidden health scare or a false claim to have stopped"
---

The director wants to act, and an act needs more than two things that go together. Fourteen
chapters go from asking what would have happened otherwise to saying how wrong we might be.
