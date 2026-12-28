---
title: "Digital Health Systems and Infrastructure"
date: 2024-01-06
weight: 130
params:
  kind: lecture
  subtitle: "What must stand behind the screen?"
  parts:
    - title: "What digital health is"
      chapters:
        - dir: landscape
          question: "Forty apps in one province. What are they all for?"
          data: [apps]
        - dir: system
          question: "What has to work before one visit can be typed in?"
          data: [facilities]
        - dir: ground
          question: "Can a health centre be digital when the power goes off at noon?"
          data: [facilities, connect]
    - title: "Building it"
      chapters:
        - dir: architecture
          question: "Why does one nurse type the same name seven times?"
          data: [apps, facilities]
        - dir: registries
          question: "How many places of care are there, and who says so?"
          data: [lists, facilities]
        - dir: hosting
          question: "Where should the machines stand?"
          data: [load]
        - dir: reliability
          question: "Is 99% good enough?"
          data: [outages, load]
        - dir: security
          question: "What happens to patients when a hospital is attacked?"
          data: [breaches, facilities, outages]
          invented: "a drill, timed step by step"
        - dir: safety
          question: "How can a small update harm somebody?"
          data: [releases, outages]
    - title: "Reaching people"
      chapters:
        - dir: telehealth
          question: "Which visits can happen from home?"
          data: [facilities]
          invented: "ten reasons for a visit, and the speed of travel"
        - dir: portal
          question: "What happens when patients read their own record?"
          data: [online]
          invented: "one clinic of the province and its numbers"
        - dir: divide
          question: "Does a digital door open for everybody?"
          data: [online, connect, district]
          invented: "the share of people who get past each step"
        - dir: evidence
          question: "Forty-eight thousand downloads. Is anybody better?"
          data: [apps, beatblues]
    - title: "Running it for a country"
      chapters:
        - dir: governance
          question: "Everybody wants a standard. Whose?"
          data: [apps]
        - dir: ownership
          question: "The software is free. What does it cost?"
          data: [costs, apps, facilities]
        - dir: scale
          question: "It worked in five places. Why not in 120?"
          data: [rollout, facilities]
        - dir: countries
          question: "What did other countries get right, and what went wrong?"
          data: [online]
    - title: "Data across borders"
      chapters:
        - dir: borders
          question: "Can a pharmacy in another country read my prescription?"
          data: [eu-prescriptions]
          invented: "a traveller, his pharmacy and his tablets"
        - dir: reuse
          question: "Who may use a nation's records, and for what?"
          data: [permits, district]
    - title: "Making it work"
      chapters:
        - dir: needs
          question: "What does the clinic need, and who asked the nurse?"
          data: []
          invented: "a front desk with its nurse, its patients and its minutes"
        - dir: team
          question: "Who fixes it when the engineer is on holiday?"
          data: [rollout, facilities]
          invented: "the minutes that each call for help takes"
        - dir: learning
          question: "The data arrive every night. What changed because of them?"
          data: [cases, rollout, reports]
        - dir: models
          question: "What must stand around a model before we switch it on?"
          data: [heart]
          simulated: "24 months of patients, drawn from the folder"
        - dir: practice
          question: "How do we start on Monday?"
          data: [apps, facilities, costs, rollout, heart]
---

One record has reached another hospital, and now the ministry wants it for a whole
province, every day. Twenty-four chapters go from what digital health is to the power,
machines, rules, money and people that keep a screen alive, and to the European Health
Data Space.
