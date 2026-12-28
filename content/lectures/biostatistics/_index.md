---
title: "Biostatistics"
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
          data: [heart]
        - dir: data
          question: "One patient's cholesterol is 564. How surprised should we be?"
          data: [heart]
    - title: "Before we test anything"
      chapters:
        - dir: hypothesis
          question: "Before blaming cholesterol for chest pain, what must we check?"
          data: [heart]
          simulated: "a town around the clinic"
        - dir: power
          question: "How many patients does it take before we can believe a difference?"
          data: [heart]
          simulated: "thousands of runs of a new study on the computer"
    - title: "Comparing groups"
      chapters:
        - dir: independence
          question: "We found a clear difference that makes no medical sense. Why?"
          data: [heart, cleveland, followup]
        - dir: par-meandiff
          question: "Is the lower heart rate of sick patients real, or a lucky draw?"
          data: [heart, followup]
          simulated: "10,000 small studies with nothing going on"
        - dir: nonpar-meandiff
          question: "How do you compare groups when the average describes nobody?"
          data: [heart, followup]
          invented: "two sets of numbers with one median"
    - title: "Predicting and judging"
      chapters:
        - dir: cor
          question: "How much lower is the highest heart rate in older patients?"
          data: [heart, anscombe]
        - dir: glm
          question: "Can we tell whether the patient in front of us has heart disease?"
          data: [heart, followup]
        - dir: appraisal
          question: "Would a stranger believe what we are about to publish?"
          data: [heart, followup, cleveland]
          simulated: "20 columns of random numbers, and a crowd of 100,000 people"
---

You are new at a heart clinic. The doctor has a folder of 303 patients, copied
many times, and hopes that there is a paper in it. Ten chapters go from what a
typical patient looks like to whether a stranger would believe that paper.
