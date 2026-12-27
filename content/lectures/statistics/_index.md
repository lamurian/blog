---
title: "Statistics"
date: 2020-10-31
weight: 15
params:
  kind: lecture
  subtitle: "Why should anyone believe a number?"
  parts:
    - title: "The ground rules"
      chapters:
        - dir: variation
          question: "Two honest teams, two answers. Who is wrong?"
        - dir: probability
          question: "Two children fall ill on the same day. Coincidence?"
        - dir: distributions
          question: "How do you draw chance itself?"
        - dir: estimation
          question: "Mean, median or something between: which guess is best?"
        - dir: likelihood
          question: "Which explanation makes our data least surprising?"
    - title: "Inference without recipes"
      chapters:
        - dir: bootstrap
          question: "How can one sample speak for samples we never drew?"
        - dir: power
          question: "How do we plan a study that no formula fits?"
        - dir: design
          question: "Can a clever plan replace a thousand patients?"
        - dir: multiplicity
          question: "How often may we look before luck finds us?"
    - title: "One model, many shapes"
      chapters:
        - dir: linear-model
          question: "Are all those tests one test?"
        - dir: diagnostics
          question: "Can one country bend the line for all?"
        - dir: curves
          question: "What if the truth is not a line?"
        - dir: counts
          question: "What if a few people make up most of the count?"
        - dir: selection
          question: "Which variables deserve a place, and does the model travel?"
    - title: "When data misbehave"
      chapters:
        - dir: missing
          question: "What do the blanks know?"
        - dir: error
          question: "What if the ruler itself wobbles?"
        - dir: dependence
          question: "Are a hundred readings of ten people a hundred facts?"
    - title: "Doors to other rooms"
      chapters:
        - dir: time
          question: "Can last year tell us about next month?"
        - dir: survival
          question: "How long do people live, when most are still alive?"
        - dir: causal
          question: "What if the same people had not quit?"
        - dir: bayes
          question: "What did we believe before, and what now?"
    - title: "The whole road"
      chapters:
        - dir: practice
          question: "Same data, ten analysts, ten answers. Now what?"
---

The report on the 303 heart patients comes back with four words in the margin: "How
do you know?" Twenty-two chapters answer them, from why two honest teams disagree to
why ten honest analysts do, and show what to do when the usual recipe fails. You can
start here without R or statistics; the R code behind every number is one click away,
and every chapter has slides.
