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
          invented: "a visit typed at one desk, four faults and a telephone call"
        - dir: ground
          question: "Can a health centre be digital when the power goes off at noon?"
          data: [facilities, connect]
          simulated: "one day's visits and line cuts at a health centre"
    - title: "Building it"
      chapters:
        - dir: architecture
          question: "Why does one nurse type the same name seven times?"
          data: [apps, facilities]
          invented: "a desk with seven programs and a woman expecting a child"
        - dir: registries
          question: "How many places of care are there, and who says so?"
          data: [lists, facilities]
        - dir: hosting
          question: "Where should the machines stand?"
          data: [load]
        - dir: reliability
          question: "Is 99% good enough?"
          data: [outages, load]
          invented: "one day with a last copy and a stop"
        - dir: security
          question: "What happens to patients when a hospital is attacked?"
          data: [breaches, facilities, outages]
          invented: "a drill timed step by step, five risks and the minutes to type a form"
        - dir: safety
          question: "How can a small update harm somebody?"
          data: [releases, outages]
          simulated: "10,000 more years of changes"
          invented: "a morning with a blank allergy box and its patient, and two ratings of the hazard"
    - title: "Reaching people"
      chapters:
        - dir: telehealth
          question: "Which visits can happen from home?"
          data: [facilities]
          invented: "a patient from a village, ten reasons for a visit, the speed of travel, and shares and minutes of calls"
        - dir: portal
          question: "What happens when patients read their own record?"
          data: [online]
          invented: "a patient at the desk, and the readings of one clinic of the province"
        - dir: divide
          question: "Does a digital door open for everybody?"
          data: [online, connect, district]
          invented: "a booking desk that closes, and the share of people who get past each step"
        - dir: evidence
          question: "Forty-eight thousand downloads. Is anybody better?"
          data: [apps, beatblues]
    - title: "Running it for a country"
      chapters:
        - dir: governance
          question: "Everybody wants a standard. Whose?"
          data: [apps]
          invented: "a meeting, its claims, its rules and its decisions"
        - dir: ownership
          question: "The software is free. What does it cost?"
          data: [costs, apps, facilities]
          invented: "a donor, and a second system that is cheaper to run"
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
          invented: "a traveller, a pharmacy and some tablets, and a patient with a medicine to keep private"
        - dir: reuse
          question: "Who may use a nation's records, and for what?"
          data: [permits, district]
          invented: "five requests for data, and a rule for who opts out"
    - title: "Making it work"
      chapters:
        - dir: needs
          question: "What does the clinic need, and who asked the nurse?"
          data: []
          invented: "a front desk with its nurse, its patients and its minutes, and the change the nurse makes"
        - dir: team
          question: "Who fixes it when the engineer is on holiday?"
          data: [rollout, facilities]
          simulated: "2,000 runs of three years of staff leaving"
          invented: "a fortnight without the engineer, the minutes that each call for help takes and how many staff leave"
        - dir: learning
          question: "The data arrive every night. What changed because of them?"
          data: [cases, rollout, reports]
          simulated: "spot checks of 20 visits, drawn 5,000 times"
          invented: "the days of most steps in a round of learning, and three duties on a dashboard"
        - dir: models
          question: "What must stand around a model before we switch it on?"
          data: [heart]
          simulated: "24 months of patients, drawn from the folder"
          invented: "a brochure, four faults in what arrives, and the time and staff of a line in a log"
        - dir: practice
          question: "How do we start on Monday?"
          data: [apps, facilities, costs, rollout, heart]
          invented: "a woman and her child who is due a second vaccination"
---

The ministry wants a record from every place of care in an invented province, every
day, and wants to hear on one page how. Twenty-four chapters follow the power,
machines, rules, money and people behind a record on a screen, and end with that
page.
