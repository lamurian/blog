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
          simulated: "the patients of two hospitals, and 2,000 patients of whom some stop coming"
          invented: "three people watched with gaps, and three patients' visit dates"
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
          simulated: "studies of patients whose hazard ratio we set"
          invented: "three people with their slips, and a patient of 95"
        - dir: checks
          question: "How would the model tell us that it is wrong?"
          data: [pbc, pbcseq]
          simulated: "deaths for which the model is right"
          invented: "a patient of 95 with a bilirubin of 40"
        - dir: non-proportional
          question: "What if the treatment helps later, or only at first?"
          data: [veteran, gbsg]
          simulated: "patients whose treatment works for one year only, and studies with a known answer"
          invented: "frail and sturdy people with set risks of dying"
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
          simulated: "people whose ages at death we know, and two groups of 2,000 patients"
    - title: "More than one event"
      chapters:
        - dir: multi-state
          question: "Where will the patient be in ten years?"
          data: [mgus2, pbc]
          simulated: "patients whose true shares we know"
          invented: "two men aged 60 and 80"
        - dir: recurrent
          question: "How do you count something that happens again and again?"
          data: [cgd, bladder1]
          simulated: "500 trials in patients whose events come back, and patients given a drug that only kills"
          invented: "a patient with four infections in one year"
    - title: "Using it"
      chapters:
        - dir: prediction
          question: "How good is a forecast about one life?"
          data: [rotterdam, gbsg]
          simulated: "20,000 patients whose true chances we set"
          invented: "the patient who asks for a forecast"
        - dir: planning
          question: "How many deaths does a study need?"
          data: [colon]
          simulated: "trials of a drug whose effect we set"
          invented: "three deaths among 500 patients"
---

The doctor wants to say that patients live longer with a new drug, which the clinic
has not yet started, and hopes to show it from the clinic's own records. Those records
follow nobody, so we learn on other people's studies what such a comparison would be
worth. The answer ends in a plan for a trial.
