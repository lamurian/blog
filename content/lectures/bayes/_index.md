---
title: "Bayesian Statistics"
date: 2022-09-17
weight: 100
params:
  kind: lecture
  subtitle: "How should a number change our mind?"
  parts:
    - title: "Beliefs"
      chapters:
        - dir: updating
          question: "How much should one more patient change our mind?"
        - dir: families
          question: "Is there a shortcut for the sums?"
        - dir: priors
          question: "Who decides what we believed before?"
    - title: "The engine"
      chapters:
        - dir: computation
          question: "How do you explore a landscape you cannot see?"
        - dir: regression
          question: "How sure is a line, and how sure is a forecast for one patient?"
        - dir: outcomes
          question: "What if the answer is yes, a count or \"several days\"?"
        - dir: hierarchies
          question: "How much should one health centre learn from the others?"
    - title: "Doubting the model"
      chapters:
        - dir: checking
          question: "Could our model have made the data we saw?"
        - dir: comparison
          question: "How do we choose between two models that both fit?"
    - title: "Medicine"
      chapters:
        - dir: trials
          question: "May we look at the results before the end?"
        - dir: evidence
          question: "How sceptical should we have been?"
        - dir: unknowns
          question: "Can we treat a blank as one more thing we do not know?"
        - dir: maps
          question: "Does the province next door tell us anything?"
    - title: "Acting"
      chapters:
        - dir: decisions
          question: "When is it right to act without being sure?"
---

Everybody at the clinic already believes something before the first number arrives.
Fourteen chapters go from changing one's mind by the right amount to deciding what to do.
You can start here without R or statistics; the R code behind every number is one click away,
and every chapter has slides.
