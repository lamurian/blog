---
title: "Bayesian Statistics"
date: 2022-09-17
weight: 110
aliases:
  - /lectures/bayes/
params:
  kind: lecture
  subtitle: "How should a number change our mind?"
  parts:
    - title: "Beliefs"
      chapters:
        - dir: updating
          question: "How much should one more patient change our mind?"
          data: [heart]
          invented: "what the director remembers from an earlier post"
        - dir: families
          question: "Is there a shortcut for the sums?"
          data: [dengue, bp]
          invented: "what the doctor remembers from before"
        - dir: priors
          question: "Who decides what we believed before?"
          data: [heart, bp]
          simulated: "patients drawn from a belief"
          invented: "the people who were asked, and their answers"
    - title: "The engine"
      chapters:
        - dir: computation
          question: "How do you explore a landscape you cannot see?"
          data: [heart]
          simulated: "a ridge with a known answer, to test a sampler"
        - dir: regression
          question: "How sure is a line, and how sure is a forecast for one patient?"
          data: [bp]
          invented: "the woman of sixty who is waiting"
        - dir: outcomes
          question: "What if the answer is yes, a count or \"several days\"?"
          data: [heart, hospitals, measles, nhanes]
        - dir: hierarchies
          question: "How much should one health centre learn from the others?"
          data: [ghana, therapy]
          simulated: "districts of 32 health centres"
    - title: "Doubting the model"
      chapters:
        - dir: checking
          question: "Could our model have made the data we saw?"
          data: [measles]
          simulated: "epidemics that the model makes up, and worlds with a known truth that test the program"
        - dir: comparison
          question: "How do we choose between two models that both fit?"
          data: [bp, measles]
    - title: "Medicine"
      chapters:
        - dir: trials
          question: "May we look at the results before the end?"
          data: [trial, heart, isis2]
          simulated: "thousands of further trials of programmes whose effect we set"
        - dir: evidence
          question: "How sceptical should we have been?"
          data: [dat-li2007]
          invented: "one more trial, which finds no difference"
        - dir: unknowns
          question: "Can we treat a blank as one more thing we do not know?"
          data: [hospitals, cohort]
          simulated: "600 patients with a third of their cholesterol hidden, and noise added to real blood pressures"
        - dir: maps
          question: "Does the province next door tell us anything?"
          data: [dengue]
          simulated: "two countries"
    - title: "Acting"
      chapters:
        - dir: decisions
          question: "When is it right to act without being sure?"
          data: [trial, heart]
          invented: "the points that each outcome costs, and the price of a further trial"
---

Everybody at the clinic already believes something before the first number arrives.
Fourteen chapters go from changing one's mind by the right amount to deciding what to do.
