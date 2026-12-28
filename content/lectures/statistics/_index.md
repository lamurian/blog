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
          simulated: "teams of people drawn from a pretend town, and a waiting room"
        - dir: probability
          question: "Two children fall ill on the same day. Coincidence?"
          data: [measles]
          simulated: "epidemics with the days dealt out by chance, and a village where every day is equally likely"
        - dir: distributions
          question: "How do you draw chance itself?"
          data: [measles, heart, words]
          simulated: "patients drawn from the normal curve"
        - dir: estimation
          question: "Mean, median or something between: which guess is best?"
          data: [words, heart]
          simulated: "samples drawn from the real times, and values from bell curves"
        - dir: likelihood
          question: "Which explanation makes our data least surprising?"
          data: [heart, cohort]
          simulated: "three worlds, and 10,000 groups of ten patients from each"
          invented: "sixty patients with pain in a hundred, and two kinds of clinic"
    - title: "Inference without recipes"
      chapters:
        - dir: bootstrap
          question: "How can one sample speak for samples we never drew?"
          data: [meps, heart, ghana]
          simulated: "teams drawn from a pretend town, and redraws of them"
        - dir: power
          question: "How do we plan a study that no formula fits?"
          data: [heart, ghana]
          simulated: "pilots and trials of a walking programme"
        - dir: design
          question: "Can a clever plan replace a thousand patients?"
          data: [heart, ghana, isis2]
          simulated: "a trial of a drug in the folder's patients"
        - dir: multiplicity
          question: "How often may we look before luck finds us?"
          data: [mind, isis2]
          simulated: "trials of a useless drug and of one that works, and studies of 200 questions"
          invented: "one look at a blood pressure trial, and its result in men and women"
    - title: "One model, many shapes"
      chapters:
        - dir: linear-model
          question: "Are all those tests one test?"
          data: [heart, bp, followup]
        - dir: diagnostics
          question: "Can one country bend the line for all?"
          data: [spending]
          simulated: "data that break each promise of the model"
          invented: "countries that do not exist, added to show what one point can do"
        - dir: curves
          question: "What if the truth is not a line?"
          data: [bp, cohort]
          simulated: "patients in whom a measurement raises an outcome"
          invented: "a rise of 10 mm Hg in everybody of 70 and over"
        - dir: counts
          question: "What if a few people make up most of the count?"
          data: [measles, meps, cohort]
          simulated: "outbreaks and villages of made-up children"
        - dir: selection
          question: "Which variables deserve a place, and does the model travel?"
          data: [cleveland, hospitals]
          simulated: "studies of 100 patients with nothing to find"
    - title: "When data misbehave"
      chapters:
        - dir: missing
          question: "What do the blanks know?"
          data: [hospitals, cleveland, ghana]
          simulated: "readings that we hide ourselves"
        - dir: error
          question: "What if the ruler itself wobbles?"
          data: [ghana, cohort]
          simulated: "noise added to the recorded pressures and ages, and a world where only age and sex kill"
        - dir: dependence
          question: "Are a hundred readings of ten people a hundred facts?"
          data: [words, ghana]
          simulated: "lotteries of imaginary coffee, trials in health centres, and people reading flashed words"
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
          simulated: "a district with nothing to find, and walkers on a hill"
          invented: "what the doctor and a colleague believed before"
    - title: "The whole road"
      chapters:
        - dir: practice
          question: "Same data, ten analysts, ten answers. Now what?"
          data: [cohort, heart]
          invented: "ten colleagues and their answers to one question"
---

The clinic's report on a folder of heart patients comes back from upstairs with
four words in the margin, and it goes no further until they are answered. The
chapters ask what a number rests on, from two teams who measure one town to ten
analysts who share one file, and show what to do when the usual recipe fails.
