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
          invented: "a card with the doctor's three signs of worry"
        - dir: visualization
          question: "Can a chart make a small difference look huge?"
          data: [heart]
    - title: "How a machine learns"
      chapters:
        - dir: mathematics
          question: "How does a computer decide which two patients are alike?"
          data: [heart]
          invented: "a crowd in which 1 person in 100 is ill"
        - dir: workflow
          question: "How would we know that a machine learnt anything worth knowing?"
          data: [heart]
          simulated: "columns of random numbers, and diagnoses decided by chance"
    - title: "Trying it out"
      chapters:
        - dir: algorithms
          question: "Can a machine learn who is sick from seven simple measurements?"
          data: [heart]
          simulated: "212 points scattered at random, and a column of random numbers"
        - dir: evaluation
          question: "A model is right 95 times in 100. Should we buy it?"
          data: [heart]
          invented: "a town of 1,000 people"
    - title: "Out in the world"
      chapters:
        - dir: neural-networks
          question: "Can a machine that reads pictures be right for the wrong reason?"
          data: [heart]
          invented: "small pictures, the hospital they come from and four short notes"
        - dir: practice
          question: "When the machine misses somebody, who is responsible?"
          data: [heart]
          simulated: "forty weeks of new patients, drawn from the folder"
---

A senior doctor at a heart clinic asks whether a machine could learn from
earlier patients and judge the next one. Eight chapters try it on 303 records
from the Cleveland Clinic. They start with a rule written on a card and end with
who answers when a machine misses somebody.
