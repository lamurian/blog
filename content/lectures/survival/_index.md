---
title: "Survival Analysis"
date: 2021-09-04
weight: 80
params:
  kind: lecture
  subtitle: "How long, when nobody can wait to see?"
  parts:
    - title: "Starting the clock"
      chapters:
        - dir: time-zero
          question: "Two hospitals, one disease, two survival times. Who started the clock?"
        - dir: curves
          question: "How far to the right may we believe a curve?"
        - dir: logrank
          question: "Do two curves differ, or only their last few patients?"
        - dir: hazard
          question: "When is the most dangerous day?"
    - title: "Comparing like with like"
      chapters:
        - dir: cox
          question: "How do you compare two dangers without knowing either?"
        - dir: checks
          question: "How would the model tell us that it is wrong?"
        - dir: non-proportional
          question: "What if the treatment helps later, or only at first?"
        - dir: aft
          question: "Can we say it in months instead of ratios?"
    - title: "When time plays tricks"
      chapters:
        - dir: time-dependent
          question: "Did the new heart help, or did only the survivors get one?"
        - dir: truncation
          question: "Who died before we could count them?"
    - title: "More than one event"
      chapters:
        - dir: multi-state
          question: "Where will the patient be in ten years?"
        - dir: recurrent
          question: "How do you count something that happens again and again?"
    - title: "Using it"
      chapters:
        - dir: prediction
          question: "How good is a forecast about one life?"
        - dir: planning
          question: "How many deaths does a study need?"
---

The doctor no longer asks whether, but when: until death, until the disease returns,
until a new heart arrives. Fourteen chapters go from starting the clock to telling one
patient what lies ahead. You can start here without R or statistics; the R code behind every
number is one click away, and every chapter has slides.
