---
title: "Data Visualization"
date: 2022-09-03
weight: 50
aliases:
  - /lectures/dataviz/
params:
  kind: lecture
  subtitle: "Can a chart be clear and honest at once?"
  parts:
    - title: "Clear at a glance"
      chapters:
        - dir: purpose
          question: "Every number is correct, so why can nobody say what it shows?"
          data: [heart]
        - dir: perception
          question: "Why do some charts make sense at once and others take three looks?"
          data: [heart]
    - title: "Showing the patients"
      chapters:
        - dir: distribution
          question: "What hides behind two bars that show two averages?"
          data: [heart]
        - dir: uncertainty
          question: "What do the little lines on top of a chart tell us?"
          data: [heart]
        - dir: change
          question: "If the average goes down, has everyone improved?"
          data: [followup]
    - title: "Being straight with readers"
      chapters:
        - dir: distortion
          question: "Can a chart mislead when every number in it is true?"
          data: [heart]
          simulated: "twenty plots of unrelated random numbers"
        - dir: audience
          question: "A patient points at our chart and asks: so what is my risk?"
          data: [heart]
        - dir: reporting
          question: "What must we hand over so that others can check our figures?"
          data: [heart, cleveland]
---

The study of the heart patients is written up, and the journal sends the
figures back. Eight chapters repair them until a reader sees the point at a
glance and can check that it is true.
