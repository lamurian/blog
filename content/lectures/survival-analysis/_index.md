---
title: "Survival Analysis"
date: 2021-09-04
weight: 90
aliases:
  - /lectures/survival/
params:
  kind: lecture
  subtitle: "How long, when nobody can wait to see?"
  parts:
    - title: "Starting the clock"
      chapters:
        - dir: time-zero
          question: "Two hospitals, one disease, two survival times. Who started the clock?"
          data: [cohort]
          simulated: "the patients of two hospitals"
        - dir: curves
          question: "How far to the right may we believe a curve?"
          data: [colon]
          simulated: "2,000 trials of 310 patients each"
        - dir: logrank
          question: "Do two curves differ, or only their last few patients?"
          data: [colon, veteran]
          simulated: "trials of 100 patients a group"
        - dir: hazard
          question: "When is the most dangerous day?"
          data: [cohort, veteran, survexp-us]
          simulated: "2,000 patients of two kinds"
    - title: "Comparing like with like"
      chapters:
        - dir: cox
          question: "How do you compare two dangers without knowing either?"
          data: [pbc]
        - dir: checks
          question: "How would the model tell us that it is wrong?"
          data: [pbc, pbcseq]
          simulated: "deaths for which the model is right"
        - dir: non-proportional
          question: "What if the treatment helps later, or only at first?"
          data: [veteran, gbsg]
          simulated: "patients whose treatment works for one year only"
        - dir: aft
          question: "Can we say it in months instead of ratios?"
          data: [rotterdam]
          simulated: "patients with a known answer"
    - title: "When time plays tricks"
      chapters:
        - dir: time-dependent
          question: "Did the new heart help, or did only the survivors get one?"
          data: [jasa, pbcseq]
          simulated: "1,000 transplant programmes in which a new heart does nothing"
        - dir: truncation
          question: "Who died before we could count them?"
          data: [cohort, pbcseq]
          simulated: "two groups of 2,000 patients"
    - title: "More than one event"
      chapters:
        - dir: multi-state
          question: "Where will the patient be in ten years?"
          data: [mgus2, pbc]
        - dir: recurrent
          question: "How do you count something that happens again and again?"
          data: [cgd, bladder1]
          simulated: "500 trials in patients whose events come back"
    - title: "Using it"
      chapters:
        - dir: prediction
          question: "How good is a forecast about one life?"
          data: [rotterdam, gbsg]
        - dir: planning
          question: "How many deaths does a study need?"
          data: [colon]
          simulated: "trials of a drug whose effect we set"
---

The doctor no longer asks whether, but when: until death, until the disease returns,
until a new heart arrives. Fourteen chapters go from starting the clock to telling one
patient what lies ahead.
