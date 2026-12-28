---
title: "Psychological Statistics"
date: 2023-07-01
weight: 20
aliases:
  - /lectures/stats-in-psych/
params:
  kind: lecture
  subtitle: "Can we measure how people feel?"
  coverNote: "The picture is drawn from a simulated trial."
  parts:
    - title: "Scores and what moves them"
      chapters:
        - dir: constructs
          question: "How do you put a number on how somebody feels?"
          data: [heart, mind, therapy]
        - dir: effect
          question: "Three points better on a depression score. Is that a lot?"
          data: [therapy, nhanes, phq-change]
        - dir: anova
          question: "Both groups felt better. Did counselling do more than phone calls?"
          data: [therapy]
          simulated: "two made-up examples of 2,000 people in two groups"
        - dir: regression
          question: "Does stress weigh the same on everyone?"
          data: [mind]
          simulated: "5,000 people"
    - title: "Can we trust the questions?"
      chapters:
        - dir: ordinal
          question: "Can we simply add up answers such as “several days”?"
          data: [nhanes]
          simulated: "people with a hidden amount of tiredness"
        - dir: reliability
          question: "If your score changes in a week, have you really changed?"
          data: [therapy, mind, diagnoses]
          simulated: "1,000 people with two unrelated traits, and noise added to the students' scores"
        - dir: efa
          question: "Do 23 questions on mood, worry and sleep ask about one thing?"
          data: [mind]
        - dir: cfa
          question: "Does our idea of what the questions measure hold up on new people?"
          data: [mind]
    - title: "The same for everyone?"
      chapters:
        - dir: invariance
          question: "Does a question mean the same to somebody with heart trouble?"
          data: [nhanes]
          invented: "lines for two groups that show how a ruler can differ"
        - dir: irt
          question: "Are heart patients sadder, or simply more tired?"
          data: [nhanes]
          invented: "two patients' answers"
    - title: "Visits, reasons and causes"
      chapters:
        - dir: mixed
          question: "Was it the therapy that helped, or the therapist?"
          data: [therapy, beatblues]
        - dir: glmer
          question: "Who is likely to turn up for the next session?"
          data: [therapy, words]
        - dir: path
          question: "If counselling helps, how does it do it?"
          data: [therapy]
          simulated: "100,000 patients"
        - dir: sem
          question: "Does poor sleep bring low mood, or is it the other way round?"
          data: [mind, therapy]
          simulated: "noise added to the students' stress scores"
    - title: "Beyond one study"
      chapters:
        - dir: meta
          question: "What do 167 trials of a sleep therapy say when read together?"
          data: [insomnia]
        - dir: replication
          question: "Is our own finding solid enough to tell patients about?"
          data: [therapy, beatblues, heart]
          simulated: "1,000 studies of two groups of 40, 10,000 small trials and the next trial tried out on the computer"
---

Of 164 patients in a folder who had no heart disease, 125 reported chest pain
to their examiners, and nothing records how any of them felt. A psychologist
joins the clinic where you look after the numbers. Sixteen chapters go from
putting a number on a feeling to asking whether a result would happen again.
