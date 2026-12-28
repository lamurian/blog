---
title: "Artificial Intelligence"
date: 2022-03-05
weight: 40
aliases:
  - /lectures/aidv-fkui/
  - /note/aidv-fkui/
params:
  kind: lecture
  subtitle: "Could a machine tell who is sick?"
  parts:
    - title: "Looking before learning"
      chapters:
        - dir: introduction
          question: "Could a machine judge a new patient the way a doctor does?"
          data: [heart]
        - dir: visualization
          question: "Can a chart make a small difference look huge?"
          data: [heart]
    - title: "How a machine learns"
      chapters:
        - dir: mathematics
          question: "How does a computer decide which two patients are alike?"
          data: [heart]
        - dir: workflow
          question: "How would we know that a machine learnt anything worth knowing?"
          data: [heart]
          simulated: "columns of random numbers"
    - title: "Trying it out"
      chapters:
        - dir: algorithms
          question: "Can a machine learn who is sick from seven simple measurements?"
          data: [heart]
          simulated: "212 points scattered at random"
        - dir: evaluation
          question: "A model is right 95 times in 100. Should we buy it?"
          data: [heart]
          invented: "a town of 1,000 people"
    - title: "Out in the world"
      chapters:
        - dir: neural-networks
          question: "Can a machine that reads pictures be right for the wrong reason?"
          data: [heart]
          invented: "small pictures, and the hospital they come from"
        - dir: practice
          question: "When the machine misses somebody, who is responsible?"
          data: [heart]
          simulated: "forty weeks of new patients, drawn from the folder"
---

The same clinic and the same 303 heart patients, and a new question: could a
machine do part of the doctor's job? Eight chapters go from a first rule written
by hand to who answers for a machine's mistakes.
