---
title: "Statistics"
date: 2020-10-31
weight: 30
params:
  kind: lecture
  subtitle: "Why should anyone believe a number?"
  parts:
    - title: "The ground rules"
      chapters:
        - dir: variation
          question: "Two honest teams, two answers. Who is wrong?"
          data: [heart, cohort]
        - dir: probability
          question: "Two children fall ill on the same day. Coincidence?"
          data: [measles]
          simulated: "epidemics in a village where every day is equally likely"
        - dir: distributions
          question: "How do you draw chance itself?"
          data: [measles, heart, words]
          simulated: "patients drawn from the normal curve"
        - dir: estimation
          question: "Mean, median or something between: which guess is best?"
          data: [words, heart]
          simulated: "samples of 20 answers"
        - dir: likelihood
          question: "Which explanation makes our data least surprising?"
          data: [heart, cohort]
          simulated: "three worlds, and 10,000 groups of ten patients from each"
    - title: "Inference without recipes"
      chapters:
        - dir: bootstrap
          question: "How can one sample speak for samples we never drew?"
          data: [meps, heart, ghana]
        - dir: power
          question: "How do we plan a study that no formula fits?"
          data: [heart, ghana]
          simulated: "a trial of a walking programme, rehearsed on the computer"
        - dir: design
          question: "Can a clever plan replace a thousand patients?"
          data: [heart, ghana, isis2]
          simulated: "a trial of a drug in the folder's patients"
        - dir: multiplicity
          question: "How often may we look before luck finds us?"
          data: [mind, isis2]
          simulated: "trials of a useless drug"
    - title: "One model, many shapes"
      chapters:
        - dir: linear-model
          question: "Are all those tests one test?"
          data: [heart, bp, followup]
        - dir: diagnostics
          question: "Can one country bend the line for all?"
          data: [spending]
          simulated: "data that break each promise of the model"
        - dir: curves
          question: "What if the truth is not a line?"
          data: [bp, cohort]
          simulated: "patients in whom a measurement raises an outcome"
        - dir: counts
          question: "What if a few people make up most of the count?"
          data: [measles, meps, cohort]
        - dir: selection
          question: "Which variables deserve a place, and does the model travel?"
          data: [cleveland, hospitals]
          simulated: "studies of 100 patients with nothing to find"
    - title: "When data misbehave"
      chapters:
        - dir: missing
          question: "What do the blanks know?"
          data: [hospitals, cleveland, ghana]
        - dir: error
          question: "What if the ruler itself wobbles?"
          data: [ghana, cohort]
          simulated: "noise added to the recorded pressures, and a world where only age and sex kill"
        - dir: dependence
          question: "Are a hundred readings of ten people a hundred facts?"
          data: [words, ghana]
          simulated: "trials in health centres"
    - title: "Doors to other rooms"
      chapters:
        - dir: time
          question: "Can last year tell us about next month?"
          data: [dengue]
        - dir: survival
          question: "How long do people live, when most are still alive?"
          data: [cohort]
        - dir: causal
          question: "What if the same people had not quit?"
          data: [nhefs]
        - dir: bayes
          question: "What did we believe before, and what now?"
          data: [ghana, heart]
          simulated: "a district with nothing to find"
          invented: "what the doctor believed before"
    - title: "The whole road"
      chapters:
        - dir: practice
          question: "Same data, ten analysts, ten answers. Now what?"
          data: [cohort, heart]
---

The report on the 303 heart patients comes back with four words in the margin: "How
do you know?" Twenty-two chapters answer them, from why two honest teams disagree to
why ten honest analysts do, and show what to do when the usual recipe fails.
