---
title: "Health Economics"
date: 2024-07-06
weight: 60
aliases:
  - /lectures/health-econ/
params:
  kind: lecture
  subtitle: "Is the exercise programme worth the money?"
  coverNote: "The picture is drawn from a simulated trial."
  parts:
    - title: "Why care is never free"
      chapters:
        - dir: scarcity
          question: "If we offer a new programme to everybody, who goes without?"
          data: [heart, spending]
          invented: "the clinic's budget, with its prices, hours and health gains"
        - dir: demand
          question: "Would a small fee keep away the patients who need care most?"
          data: [unit-costs, meps, rand-hie]
          invented: "a small clinic and how many would pay each fee"
        - dir: insurance
          question: "Who pays when one bad night costs more than a year's wages?"
          data: [meps]
          invented: "a patient with a wage and some savings, and five buyers of insurance"
        - dir: equity
          question: "Two families get the same bill. Why does it hurt one far more?"
          data: [spending, kenya]
          invented: "two households and their health bills"
    - title: "Counting cost and health"
      chapters:
        - dir: costs
          question: "What does an exercise programme really cost, and who pays?"
          data: [trial, unit-costs, spending, meps]
          invented: "the cost of a room and materials for a session, and of a course of rehabilitation in rupiah"
        - dir: expenditure
          question: "Why does the average cost of a patient describe almost nobody?"
          data: [meps]
          invented: "three bills"
        - dir: outcomes
          question: "Patients say they feel better. Can we say how much better?"
          data: [trial, eq5d, daly-weights]
          invented: "a man with angina whose lost years are counted"
    - title: "Weighing one against the other"
      chapters:
        - dir: comparison
          question: "How do we decide if the extra health justifies the extra money?"
          data: [trial, eq5d, spending]
          invented: "six ways to deliver rehabilitation, and two more options to compare by hand"
        - dir: trial
          question: "One study gave us one number. How far can we trust it?"
          data: [trial, eq5d, spending]
    - title: "Looking further ahead"
      chapters:
        - dir: model
          question: "What happens in the years after the study stops watching?"
          data: [trial, eq5d, model-inputs, lifetable, spending]
        - dir: survival
          question: "How do we guess the years that nobody has seen yet?"
          data: [model-inputs, trial, lifetable]
        - dir: uncertainty
          question: "Our answer rests on many guesses. How wrong could it be?"
          data: [trial, model-inputs, lifetable, unit-costs, spending]
          simulated: "the waits of eight patients for a heart attack"
          invented: "how many patients a decision would cover"
    - title: "Making the call"
      chapters:
        - dir: budget
          question: "It may be good value, but can the clinic afford it?"
          data: [model-inputs, lifetable, spending, trial, eq5d]
          invented: "a district and how fast it takes up the programme, four services it pays for now, two groups at different risk and a waiting list"
        - dir: appraisal
          question: "Which of two reports would you trust enough to spend money on?"
          data: [spending, model-inputs, statin-model, lifetable, trial, eq5d]
          invented: "an extra weight for health that goes to the worse off"
---

The doctor wants the exercise programme for everybody, and the director, who
holds the budget, asks what it costs, what it buys and who goes without.
Fourteen chapters go from why nothing is free to a decision.
