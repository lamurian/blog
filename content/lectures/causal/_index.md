---
title: "Causal Inference"
date: 2022-04-30
weight: 90
params:
  kind: lecture
  subtitle: "Would it have happened anyway?"
  coverNote: "The picture is drawn from an invented example."
  parts:
    - title: "Asking the question"
      chapters:
        - dir: question
          question: "What exactly are we asking when we ask why?"
        - dir: diagrams
          question: "Which columns must we hold still, and which must we leave alone?"
        - dir: selection
          question: "Can the people who are not in the table change the answer?"
    - title: "Making groups alike"
      chapters:
        - dir: matching
          question: "Can we find each patient's double?"
        - dir: overlap
          question: "What if one kind of patient always gets the treatment?"
        - dir: robust
          question: "May a machine choose the model, if we only want one number?"
    - title: "Borrowing a lottery"
      chapters:
        - dir: instruments
          question: "What does a treatment do in those who actually take it?"
        - dir: threshold
          question: "Can a birthday be an experiment?"
        - dir: differences
          question: "What would have happened to California without the new question?"
        - dir: synthetic
          question: "Can we build the comparison that does not exist?"
    - title: "Treatment over time"
      chapters:
        - dir: target-trial
          question: "Can we copy a trial out of old records?"
        - dir: time-varying
          question: "What if today's treatment depends on yesterday's result?"
    - title: "How far to trust it"
      chapters:
        - dir: heterogeneity
          question: "Does it work better for some patients than for others?"
        - dir: sensitivity
          question: "How wrong would we have to be?"
---

The director wants to act, and an act needs more than two things that go together. Fourteen
chapters go from asking what would have happened otherwise to saying how wrong we might be.
You can start here without R or statistics; the R code behind every number is one click away,
and every chapter has slides.
