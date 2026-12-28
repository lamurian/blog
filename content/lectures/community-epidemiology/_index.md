---
title: "Community Epidemiology"
date: 2025-01-04
weight: 70
aliases:
  - /lectures/comm-epid/
params:
  kind: lecture
  subtitle: "What about the people who never came?"
  coverNote: "The picture is drawn from a simulated district."
  parts:
    - title: "Beyond the clinic door"
      chapters:
        - dir: population
          question: "Who never reached the clinic?"
          data: [heart, district, villages, meps]
          simulated: "10,000 people, some with a bad knee or poor hearing"
          invented: "how many people with and without heart disease are sent to be examined"
        - dir: frequency
          question: "How common is it, and how fast does it arrive?"
          data: [cases, villages, district, cohort]
          invented: "ten people's illnesses over a year, and two illnesses of different length"
        - dir: standardisation
          question: "Is this place sicker, or just older?"
          data: [deaths]
          invented: "two towns and their death rates, and one district's count of deaths"
        - dir: description
          question: "Who falls ill, where, and at what time of year?"
          data: [dengue, cases, villages, district]
        - dir: association
          question: "One table, four numbers. How much more risk is that?"
          data: [cohort]
    - title: "Going to find out"
      chapters:
        - dir: survey
          question: "Can thirty villages speak for a whole district?"
          data: [villages, district, children, bp]
        - dir: fieldwork
          question: "What goes wrong between the doorstep and the table?"
          data: [forms]
        - dir: measurement
          question: "Can we trust what people tell us?"
          data: [district, bp, villages]
          simulated: "how a blood pressure reading wobbles"
          invented: "a question that errs equally in the old and the young"
        - dir: screening
          question: "Should we test everybody?"
          data: [district, bp]
          simulated: "people with fast and slow diseases who are screened"
          invented: "a machine that sounds an alarm, and one person's slow disease"
    - title: "Keeping watch"
      chapters:
        - dir: surveillance
          question: "Is the number of this week an alarm?"
          data: [reports, cases, villages]
          simulated: "extra outbreaks added to the district's reports"
        - dir: outbreak
          question: "What made the guests ill?"
          data: [oswego]
        - dir: transmission
          question: "Who gave it to whom, and will it stop?"
          data: [measles]
    - title: "Asking why"
      chapters:
        - dir: cohort
          question: "Who dies sooner, and how do we compare lives of different length?"
          data: [cohort]
        - dir: case-control
          question: "Can we find a cause by starting from the sick?"
          data: [cohort, oswego]
          invented: "a flu vaccine, and how much patients forget"
        - dir: confounding
          question: "Is it the cause, or only a bystander?"
          data: [cohort, district]
        - dir: burden
          question: "Where would prevention save the most lives?"
          data: [cohort, lifetable, district]
          invented: "the risks of two groups of people, deaths from two causes, and a town's strokes and backaches"
        - dir: inequality
          question: "Who is left behind when the average looks fine?"
          data: [children, villages, district, kenya]
          invented: "five fifths of children before and after a new programme"
    - title: "Acting and reporting"
      chapters:
        - dir: trial
          question: "What if we treat whole communities instead of patients?"
          data: [ghana]
        - dir: evaluation
          question: "Did the new rule work, or would it have happened anyway?"
          data: [smokefree]
          simulated: "1,000 towns and their heart attacks"
        - dir: generalizability
          question: "It was true over there. Is it true in our district?"
          data: [bp, population, ghana]
          invented: "a drug's effect on strokes, and how many people the programme would reach"
        - dir: report
          question: "What should the district do first?"
          data: [district, villages, children, cases, cohort, heart]
          invented: "a health centre's missed children in four villages"
---

The health officer of an invented district in Indonesia has to tell a meeting
what to do first. The heart clinic's folder holds 303 rows on 302 people, all of
whom came, while the officer answers for everybody who lives there. Twenty-one
lectures go from counting the sick to the one page that the officer takes to
that meeting.
