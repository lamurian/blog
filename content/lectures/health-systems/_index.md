---
title: "Health Systems and Policy Analysis"
date: 2024-05-04
weight: 140
aliases:
  - /lectures/health-system/
params:
  kind: lecture
  subtitle: "What should we do, and who will do it?"
  coverNote: "The money of Indonesia's government in 2023, from what comes in to what it is spent on. Health is in turquoise. Data: IMF, Government Finance Statistics."
  parts:
    - title: "What a health system is"
      chapters:
        - dir: whole
          question: "Who is in charge of a health system?"
          data: [options, district, villages, spending]
          invented: "one patient's week"
        - dir: performance
          question: "Which country has the best health system?"
          data: [systems, spending]
          invented: "two countries with two services each"
        - dir: coverage
          question: "Care is free. Why does so little of it arrive?"
          data: [policy]
        - dir: workforce
          question: "How many nurses are enough?"
          data: [staff, tasks, systems]
        - dir: money
          question: "Where does a health budget go before it reaches a patient?"
          data: [spending, villages]
          invented: "the budgets and beds of the districts, and one long illness"
        - dir: feedback
          question: "Why do good fixes make things worse?"
          data: []
          simulated: "the queue at one health centre, week by week"
          invented: "the centre and the numbers on its arrows"
    - title: "How policy is made"
      chapters:
        - dir: policy
          question: "If it is written down, is it a policy?"
          data: [scotland]
          invented: "the province's plan"
        - dir: agenda
          question: "Why does one problem get attention and another none?"
          data: [systems, scotland, district, villages]
        - dir: actors
          question: "Who can stop a good plan?"
          data: [actors, policy]
        - dir: documents
          question: "Can reading and listening be done rigorously?"
          data: [documents]
    - title: "Weighing the options"
      chapters:
        - dir: problem
          question: "What exactly are we trying to fix?"
          data: [policy]
        - dir: tradeoffs
          question: "How do you choose when every option is best at something?"
          data: [policy]
          invented: "the weights that three people give to five criteria"
    - title: "Trying it on a computer first"
      chapters:
        - dir: simulation
          question: "When is a model worth building, and which kind?"
          data: [policy, staff]
        - dir: stocks
          question: "Why does a new nursing school change nothing for years?"
          data: [staff, tasks]
          invented: "a nursing school and its size"
        - dir: queues
          question: "Will one more nurse shorten the wait?"
          data: [mornings]
        - dir: microsimulation
          question: "Who gains from each option?"
          data: [district, lifetable, villages, policy]
        - dir: agents
          question: "What if people change each other?"
          data: [measles]
          simulated: "200 runs of an epidemic among the children of the village"
        - dir: trust
          question: "Should a minister believe a model?"
          data: [policy, measles, scotland, options]
        - dir: robust
          question: "How do you decide when nobody knows?"
          data: [policy]
    - title: "From answer to action"
      chapters:
        - dir: implementation
          question: "Why does the same policy differ from door to door?"
          data: [staff, documents, ghana]
          invented: "the share that each link of the chain achieves"
        - dir: brief
          question: "How do you tell somebody who has ten minutes?"
          data: [policy]
        - dir: practice
          question: "What did we decide, and how would we know we were wrong?"
          data: [policy, actors, staff, heart]
---

The ministry has money for one thing, and high blood pressure is killing people. Twenty-two
chapters go from what a health system is and how policy is made to weighing options, trying them
on simulated people, and putting an answer on two pages.
