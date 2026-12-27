---
title: "Biostatistics Course"
date: 2020-09-05
weight: 10
aliases:
  - /lectures/biostat-ukrida/
  - /note/biostat-ukrida/
params:
  kind: lecture
  subtitle: "What can 303 patients tell us?"
  parts:
    - title: "Getting to know the patients"
      chapters:
        - dir: intro
          question: "What does a typical patient look like?"
        - dir: data
          question: "One patient's cholesterol is 564. How surprised should we be?"
    - title: "Before we test anything"
      chapters:
        - dir: hypothesis
          question: "Before blaming cholesterol for chest pain, what must we check?"
        - dir: power
          question: "How many patients does it take before we can believe a difference?"
    - title: "Comparing groups"
      chapters:
        - dir: independence
          question: "We found a clear difference that makes no medical sense. Why?"
        - dir: par-meandiff
          question: "Is the lower heart rate of sick patients real, or a lucky draw?"
        - dir: nonpar-meandiff
          question: "How do you compare groups when the average describes nobody?"
    - title: "Predicting and judging"
      chapters:
        - dir: cor
          question: "How much lower is the highest heart rate in older patients?"
        - dir: glm
          question: "Can we tell whether the patient in front of us has heart disease?"
        - dir: appraisal
          question: "Would a stranger believe what we are about to publish?"
---

You are new at a heart clinic, and the doctor keeps asking about the same 303
patients. Ten chapters go from what a typical patient looks like to whether you
would believe our own study. You need no R or statistics to follow; the R code
behind every number is one click away, and every chapter has slides.
